# Changelog

Registro de alterações relevantes do aplicativo **Fotogrametria** (POLITEC-MT).

Datas e versões anteriores a 1.5.3 foram reconstruídas a partir do histórico Git
do repositório; entradas mais detalhadas começam em 1.5.3.

## [1.5.3] — 2026-06-10

### Corrigido

- **Tratamento de vídeos VFR (Variable Frame Rate) na aba *Vídeo***. Em vídeos
  com PTS não uniformemente espaçados (ex.: CFTV/DVR, gravações de tela,
  smartphones modernos, vídeos repassados pelo WhatsApp), o app antigo
  incrementava o relógio interno em passos fixos de `1/r_frame_rate`,
  desacoplando o tempo exibido — e o tempo registrado nas marcações **Esq./Dir.** —
  do PTS real do frame mostrado na tela. Após esta correção:
    - O ffmpeg é invocado com `-vsync 0` (passthrough), garantindo que cada
      frame demuxado corresponda a um frame entregue pela pipe, sem duplicação
      automática.
    - O `FFmpegPlayer` mantém um cursor sincronizado com `pts_list`
      (`bisect_left` após cada seek) e expõe `current_frame_index` e
      `current_pts` após cada `read_next_frame()`.
    - O painel de vídeo exibe tempo, índice e marca tempos T_esq/T_dir
      diretamente a partir do PTS real, eliminando deriva em VFR.
    - Vídeos CFR continuam com comportamento idêntico ao anterior (validado
      em bateria de regressão com 9 vídeos, CFR e VFR).
- **`pts_list` virou autoritativo para `total_frames`**, corrigindo casos em
  que o contêiner declarava `nb_frames` inflado relativo aos PTS realmente
  presentes (problema observado em alguns contêineres VFR).
- **`_load_pts` agora tenta `frame=pts_time` antes de `frame=pkt_pts_time`**,
  compatibilizando com versões recentes do ffprobe (o nome antigo virou
  fallback).
- **Correção ortográfica em legenda do relatório PDF**: figura 5 (deslocamento
  estimado) passou de "intervalo de fonfiança" para "intervalo de confiança".

### Adicionado

- Atributos `avg_fps`, `effective_fps`, `is_vfr` em `FFmpegPlayer`. Quando
  detectada divergência > 5% entre `r_frame_rate` e `avg_frame_rate`, o app
  identifica o vídeo como VFR e o exibe no painel como
  `FPS efetivo: X (VFR — timebase nominal Y)`.
- Helper `_parse_fps_fraction` centraliza o parsing de frações ffprobe
  (`30000/1001`), tratando `0/0` e `0/1` que aparecem em vídeos sem taxa
  válida no contêiner.

### Implicação para revisão de laudos

Cálculos de velocidade realizados em versões anteriores sobre vídeos VFR podem
ter usado Δt inconsistente com o PTS real dos frames marcados. Recomenda-se
reabrir os vídeos questionados na v1.5.3 e verificar se os tempos
T_esq/T_dir registrados coincidem com os valores arquivados no laudo.

---

## [1.5.2] — 2026

- Supressão de janelas de console do ffmpeg/ffprobe no Windows
  (`CREATE_NO_WINDOW`).
- Persistência do último diretório utilizado nos diálogos de arquivo.

## [1.5.1] — 2026

- Correção de encoding de metadados no relatório PDF.
- Atualização de legendas e referências no PDF; adição do campo de
  identificação do veículo.
- Correção da persistência de filtros entre operações.

## [1.5.0] — 2026

- Correção do fluxo de exportação (`.tobytes()` para escrita robusta de
  imagens; extensões forçadas `.png`, `.zip`, `.pdf`).
- Versão inicial empacotada como instalador Inno Setup.
