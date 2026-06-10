"""
Utilitários FFmpeg/FFprobe para extração e navegação de vídeo forense.

Encapsula a comunicação com os binários FFmpeg/FFprobe via subprocess,
fornecendo uma interface Python para:
- Obtenção de metadados (resolução, FPS, duração, total de frames)
- Extração exata de timestamps (PTS) via FFprobe
- Leitura sequencial de frames como arrays numpy RGB float64 [0, 1]
"""

import bisect
import subprocess
import sys

_NO_WINDOW = getattr(subprocess, 'CREATE_NO_WINDOW', 0)
import json
import numpy as np


class FFmpegPlayer:
    """Leitor de vídeo baseado em FFmpeg com suporte a seek preciso.

    Suporta vídeos CFR (taxa constante) e VFR (taxa variável). Em VFR, o
    fluxo do ffmpeg é configurado em modo passthrough (`-vsync 0`) para que
    cada frame entregue pela pipe corresponda exatamente a um frame demuxado
    com PTS original — sem duplicação automática que confundiria o cálculo
    de timestamps na fotogrametria.

    Atributos
    ---------
    path           : str   — caminho do arquivo de vídeo
    width, height  : int   — dimensões em pixels
    fps            : float — taxa nominal (`r_frame_rate`); timebase do contêiner
    avg_fps        : float — taxa média efetiva (`avg_frame_rate`); reflete o conteúdo
    effective_fps  : float — fps a usar para UI/navegação (= avg_fps quando disponível)
    is_vfr         : bool  — True quando r_frame_rate diverge de avg_frame_rate (>5%)
    duration       : float — duração total em segundos
    total_frames   : int   — número de frames únicos (= len(pts_list) quando disponível)
    pts_list       : list[float] — timestamps exatos (PTS) de cada frame demuxado

    Após cada `read_next_frame()`:
    current_frame_index : int   — índice do frame que acabou de ser retornado
    current_pts         : float — PTS exato do frame que acabou de ser retornado
    """

    def __init__(self, path: str):
        self.path = path
        self.process: subprocess.Popen | None = None
        self.width = 0
        self.height = 0
        self.fps = 30.0
        self.avg_fps = 30.0
        self.effective_fps = 30.0
        self.is_vfr = False
        self.duration = 0.0
        self.total_frames = 0
        self.frame_size = 0
        self.pts_list: list[float] = []
        # Cursor do próximo frame a ser lido da pipe; sincronizado com pts_list
        self._frame_cursor = 0
        # Posição e tempo do último frame retornado por read_next_frame()
        self.current_frame_index = 0
        self.current_pts = 0.0
        self._load_metadata()

    def _load_metadata(self):
        """Carrega metadados do vídeo via FFprobe (formato JSON)."""
        cmd = [
            "ffprobe", "-v", "quiet", "-print_format", "json",
            "-show_format", "-show_streams", self.path
        ]
        result = subprocess.run(cmd, capture_output=True, text=True, encoding="utf-8", errors="replace", creationflags=_NO_WINDOW)
        if result.returncode != 0:
            raise RuntimeError("Erro ao ler metadata com ffprobe.")

        info = json.loads(result.stdout)
        video_stream = next(
            (s for s in info.get("streams", []) if s.get("codec_type") == "video"),
            None,
        )
        if not video_stream:
            raise RuntimeError("Nenhum stream de vídeo encontrado.")

        self.width = int(video_stream.get("width", 0))
        self.height = int(video_stream.get("height", 0))

        # FPS nominal (r_frame_rate) — granularidade do timebase do contêiner.
        # Em VFR pode ser muito maior que a taxa real (ex: 100 fps para 8 fps efetivo).
        self.fps = self._parse_fps_fraction(video_stream.get("r_frame_rate"), 30.0)

        # FPS médio (avg_frame_rate) — nb_frames / duration; reflete o conteúdo real.
        self.avg_fps = self._parse_fps_fraction(
            video_stream.get("avg_frame_rate"), self.fps
        )

        # Detecta VFR comparando r_frame_rate vs avg_frame_rate (tolerância 5%).
        if self.fps > 0 and self.avg_fps > 0:
            self.is_vfr = abs(self.fps - self.avg_fps) / self.fps > 0.05
        else:
            self.is_vfr = False

        # FPS efetivo: o que a UI deve usar para navegação e tempo de exibição.
        self.effective_fps = self.avg_fps if self.avg_fps > 0 else self.fps

        # Duração
        try:
            self.duration = float(
                video_stream.get("duration", info.get("format", {}).get("duration", 0))
            )
        except (ValueError, TypeError):
            self.duration = 0.0

        # Total de frames (estimativa inicial; refinada por _load_pts se PTS disponível)
        nb_frames = video_stream.get("nb_frames")
        if nb_frames:
            self.total_frames = int(nb_frames)
        else:
            self.total_frames = int(self.duration * self.effective_fps)

        self.frame_size = self.width * self.height * 3

        # Extração exata de timestamps (PTS)
        self._load_pts()

    @staticmethod
    def _parse_fps_fraction(frac: str | None, fallback: float) -> float:
        """Converte uma fração ffprobe (ex: '30000/1001') em float.

        Retorna fallback se a fração for inválida, vazia, '0/0' ou '0/1'.
        """
        if not frac:
            return fallback
        try:
            num, den = map(int, frac.split("/"))
            if den == 0 or num == 0:
                return fallback
            return num / den
        except (ValueError, ZeroDivisionError):
            return fallback

    def _load_pts(self):
        """Extrai a lista de PTS (Presentation Timestamps) via FFprobe.

        Tenta primeiro `pts_time` (ffprobe moderno) e cai para `pkt_pts_time`
        para compatibilidade com versões antigas. Quando bem-sucedido,
        `pts_list` se torna a fonte autoritativa de `total_frames` (substitui
        `nb_frames` do contêiner, que mente em alguns vídeos VFR).
        """
        for field in ("pts_time", "pkt_pts_time"):
            try:
                cmd_pts = [
                    "ffprobe", "-v", "error", "-select_streams", "v:0",
                    "-show_entries", f"frame={field}", "-of", "csv=p=0",
                    self.path,
                ]
                res = subprocess.run(
                    cmd_pts, capture_output=True, text=True,
                    encoding="utf-8", errors="replace",
                    timeout=30, creationflags=_NO_WINDOW,
                )
                if res.returncode != 0:
                    continue
                pts = [
                    float(x.strip())
                    for x in res.stdout.strip().split("\n")
                    if x.strip() and x.strip() != "N/A"
                ]
                if pts:
                    self.pts_list = pts
                    # pts_list é autoritativo — corrige nb_frames inflado/deflado do contêiner.
                    self.total_frames = len(pts)
                    return
            except (subprocess.TimeoutExpired, ValueError):
                continue

    def get_time_for_frame(self, frame_index: int) -> float:
        """Retorna o timestamp exato (PTS) para um dado índice de quadro.

        Se a lista de PTS estiver disponível, usa-a; caso contrário,
        calcula por interpolação linear via `effective_fps`.
        """
        if self.pts_list and 0 <= frame_index < len(self.pts_list):
            return self.pts_list[frame_index]
        ref_fps = self.effective_fps if self.effective_fps > 0 else self.fps
        return frame_index / ref_fps if ref_fps > 0 else 0.0

    def start_stream(self, start_time_sec: float = 0.0):
        """Inicia um stream de decodificação a partir do tempo especificado.

        Usa `-ss` antes de `-i` (seek rápido com decodificação até o frame
        exato) e `-vsync 0` para passthrough — cada frame demuxado vira um
        frame na pipe, sem duplicação automática que o ffmpeg insere por
        padrão para vídeos VFR.
        """
        self.close()
        start = max(0.0, float(start_time_sec))

        # Sincroniza _frame_cursor com a posição em que o ffmpeg vai aterrissar.
        if self.pts_list:
            # bisect_left → primeiro índice cujo PTS é >= start (a regra do `-ss` accurate)
            self._frame_cursor = bisect.bisect_left(self.pts_list, start)
            if self._frame_cursor >= len(self.pts_list):
                self._frame_cursor = len(self.pts_list) - 1
        else:
            ref_fps = self.effective_fps if self.effective_fps > 0 else self.fps
            self._frame_cursor = int(start * ref_fps) if ref_fps > 0 else 0

        cmd = [
            "ffmpeg", "-y",
            "-ss", str(start),
            "-i", self.path,
            "-vsync", "0",
            "-f", "image2pipe",
            "-pix_fmt", "rgb24",
            "-vcodec", "rawvideo",
            "-an", "-sn", "-",
        ]
        self.process = subprocess.Popen(
            cmd, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, bufsize=10**8,
            creationflags=_NO_WINDOW
        )

    def read_next_frame(self) -> np.ndarray | None:
        """Lê o próximo frame do stream como array numpy RGB float64 [0, 1].

        Após retornar com sucesso, `current_frame_index` e `current_pts`
        contêm o índice e o timestamp exato do frame retornado.
        Retorna None se o stream terminou.
        """
        if not self.process or not self.process.stdout:
            return None

        raw_bytes = self.process.stdout.read(self.frame_size)
        if len(raw_bytes) != self.frame_size:
            return None

        # Registra a posição do frame que está sendo retornado AGORA.
        self.current_frame_index = self._frame_cursor
        if self.pts_list and 0 <= self._frame_cursor < len(self.pts_list):
            self.current_pts = self.pts_list[self._frame_cursor]
        else:
            ref_fps = self.effective_fps if self.effective_fps > 0 else self.fps
            self.current_pts = (
                self._frame_cursor / ref_fps if ref_fps > 0 else 0.0
            )
        self._frame_cursor += 1

        arr = np.frombuffer(raw_bytes, dtype=np.uint8).reshape(
            (self.height, self.width, 3)
        )
        return arr.astype(np.float64) / 255.0

    def close(self):
        """Encerra o processo FFmpeg se estiver em execução."""
        if self.process:
            try:
                self.process.kill()
            except OSError:
                pass
            self.process = None
