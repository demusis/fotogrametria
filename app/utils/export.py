"""
Utilitários de exportação: salvar gráficos, dados e parâmetros em ZIP.

CSVs utilizam vírgula como separador e campos de texto entre aspas.
"""

import io
import csv
import zipfile
import datetime
from pathlib import Path

import numpy as np
from matplotlib.figure import Figure


def salvar_figura_para_bytes(fig: Figure, dpi: int = 200) -> bytes:
    """Renderiza uma Figure matplotlib para bytes PNG."""
    buf = io.BytesIO()
    fig.savefig(buf, format="png", dpi=dpi, bbox_inches="tight", facecolor=fig.get_facecolor())
    buf.seek(0)
    return buf.read()


def formatar_log_lente(params: dict | None) -> str:
    """Monta o texto do log de correção de distorção de lente.

    `params` é o dict devolvido por `LensCorrectionTab.get_parametros_correcao()`
    no momento em que a imagem foi enviada à fotogrametria, ou None quando a
    imagem analisada não passou pela aba Correção de Lente nesta sessão.
    """
    linhas = [
        "LOG DE CORREÇÃO DE DISTORÇÃO DE LENTE",
        "=" * 40,
        "",
    ]

    if not params:
        linhas += [
            "A imagem analisada foi aberta diretamente de arquivo e não passou",
            "pela aba 'Correção de Lente' nesta sessão. Nenhuma correção de",
            "distorção foi aplicada por este aplicativo nesta sessão.",
            "",
            "Observação: correções eventualmente aplicadas em sessões anteriores",
            "(imagem salva e reaberta) não são rastreáveis por este log.",
        ]
        return "\n".join(linhas) + "\n"

    def n(chave, casas=3):
        return f"{params[chave]:.{casas}f}"

    linhas.append(f"Registrado em: {params.get('registrado_em', 'N/A')}")
    linhas.append(
        "Distorção corrigida: "
        + ("SIM" if params["distorcao_aplicada"] else "NÃO (imagem repassada sem remapeamento)")
    )
    if params.get("tangencial_ignorada"):
        linhas.append(
            "ATENÇÃO: p1/p2 diferentes de zero com k1 = k2 = k3 = 0 — o aplicativo "
            "só remapeia a imagem quando há coeficiente radial não nulo; os "
            "coeficientes tangenciais informados NÃO foram aplicados."
        )
    linhas += [
        "",
        "Modelo",
        "------",
        "Brown-Conrady (OpenCV: cv2.initUndistortRectifyMap + cv2.remap).",
        "Os coeficientes abaixo são os exibidos na interface; são repassados",
        "ao OpenCV com o sinal invertido (distCoeffs = -[k1, k2, p1, p2, k3]).",
        "",
        "Coeficientes",
        "------------",
        f"k1 (radial)     : {n('k1')}",
        f"k2 (radial)     : {n('k2')}",
        f"k3 (radial)     : {n('k3')}",
        f"p1 (tangencial) : {n('p1')}",
        f"p2 (tangencial) : {n('p2')}",
        f"Origem do ajuste: {params['origem_ajuste']}",
    ]

    ot = params.get("otimizacao")
    if ot:
        linhas += [
            "",
            "Otimização automática (última executada)",
            "----------------------------------------",
            "Método: L-BFGS-B minimizando o desvio de linhas marcadas em relação à reta.",
            f"Linhas utilizadas: {ot['n_linhas']} ({ot['n_pontos']} pontos)",
            "Coeficientes propostos pelo otimizador (antes do truncamento a 0,001):",
            f"  k1={ot['k_bruto'][0]:.6f}  k2={ot['k_bruto'][1]:.6f}  "
            f"p1={ot['k_bruto'][2]:.6f}  p2={ot['k_bruto'][3]:.6f}  k3={ot['k_bruto'][4]:.6f}",
            f"Centro ótico usado na otimização (px): ({ot['centro_x']:.1f}, {ot['centro_y']:.1f})",
            f"Fator de normalização (meia diagonal, px): {ot['norm']:.3f}",
        ]

    linhas += [
        "",
        "Geometria",
        "---------",
        f"Dimensões da imagem de entrada (px): {params['largura_entrada']} x {params['altura_entrada']}",
        f"Centro ótico (px): ({n('centro_x', 1)}, {n('centro_y', 1)}) — {params['centro_origem']}",
        f"Distância focal adotada na matriz K (px): {n('focal_px', 1)} (maior dimensão da imagem)",
        "Matriz de câmera nova: cv2.getOptimalNewCameraMatrix com alpha = 1",
        "Interpolação: bilinear (cv2.INTER_LINEAR); borda preenchida com branco",
        "",
        "Recorte (crop)",
        "--------------",
        f"Topo    : {params['crop_topo_pct']} % ({params['crop_topo_px']} px)",
        f"Base    : {params['crop_base_pct']} % ({params['crop_base_px']} px)",
        f"Esquerda: {params['crop_esq_pct']} % ({params['crop_esq_px']} px)",
        f"Direita : {params['crop_dir_pct']} % ({params['crop_dir_px']} px)",
        f"Dimensões da imagem de saída (px): {params['largura_saida']} x {params['altura_saida']}",
        "",
        "Textos sobrepostos à imagem",
        "---------------------------",
    ]
    posicoes = ["Topo", "Meio", "Base"]
    for rotulo, chave in (("Esquerda", "texto_esq"), ("Direita", "texto_dir")):
        t = params[chave]
        if t["text"]:
            linhas.append(
                f"{rotulo}: \"{t['text']}\" (tamanho {t['size']}, posição {posicoes[t['pos']]})"
            )
        else:
            linhas.append(f"{rotulo}: (nenhum)")

    return "\n".join(linhas) + "\n"


def exportar_zip(
    caminho_zip: str,
    figuras: list[tuple[str, Figure]],
    dados_pontos: list[dict] | None = None,
    parametros: dict | None = None,
    imagem_original: np.ndarray | None = None,
    fig_regressao: Figure | None = None,
    texto_regressao: str | None = None,
    resultados_mardia: list[dict] | None = None,
    audit_log: list[str] | None = None,
    log_lente: str | None = None,
):
    """Cria um arquivo ZIP com gráficos, dados e parâmetros.

    Parâmetros
    ----------
    caminho_zip : caminho de saída do .zip
    figuras : lista de (nome_arquivo, Figure)
    dados_pontos : lista de dicts com as coordenadas marcadas
    parametros : dict com os parâmetros utilizados
    imagem_original : array (H,W,3) da imagem original
    fig_regressao : Figure matplotlib com regressão sobre a imagem
    texto_regressao : texto do resumo da regressão
    resultados_mardia : lista de dicts com resultados do teste de Mardia por grupo
    audit_log : entradas do log de auditoria
    log_lente : texto do log de correção de lente (ver `formatar_log_lente`)
    """
    data_str = datetime.date.today().isoformat()

    with zipfile.ZipFile(caminho_zip, "w", zipfile.ZIP_DEFLATED) as zf:
        # Gráficos de resultados
        for nome, fig in figuras:
            png_bytes = salvar_figura_para_bytes(fig)
            zf.writestr(nome, png_bytes)

        # Imagem da regressão sobre a foto
        if fig_regressao is not None:
            png_bytes = salvar_figura_para_bytes(fig_regressao, dpi=200)
            zf.writestr("0_regressao_sobre_imagem.png", png_bytes)

        # Dados dos pontos (CSV com vírgula e aspas)
        if dados_pontos:
            buf = io.StringIO()
            writer = csv.DictWriter(
                buf,
                fieldnames=["ponto", "x", "y", "cor", "cinza"],
                delimiter=",",
                quoting=csv.QUOTE_NONNUMERIC,
            )
            writer.writeheader()
            for row in dados_pontos:
                writer.writerow(row)
            zf.writestr(f"pontos_{data_str}.csv", buf.getvalue())

        # Parâmetros (CSV com vírgula e aspas)
        if parametros:
            buf = io.StringIO()
            writer = csv.writer(buf, delimiter=",", quoting=csv.QUOTE_NONNUMERIC)
            writer.writerow(["parametro", "valor"])
            for k, v in parametros.items():
                writer.writerow([k, v])
            zf.writestr(f"parametros_{data_str}.csv", buf.getvalue())

        # Resumo da regressão (texto plano)
        if texto_regressao:
            zf.writestr(f"regressao_{data_str}.txt", texto_regressao)

        # Resultados do teste de Mardia (CSV com vírgula e aspas)
        if resultados_mardia:
            buf = io.StringIO()
            writer = csv.DictWriter(
                buf,
                fieldnames=[
                    "grupo", "N", "resultado", "skewness_stat", "skewness_p", 
                    "kurtosis_stat", "kurtosis_p", "shapiro_x_p", "shapiro_y_p"
                ],
                delimiter=",",
                quoting=csv.QUOTE_NONNUMERIC,
            )
            writer.writeheader()
            for row in resultados_mardia:
                writer.writerow(row)
            zf.writestr(f"teste_mardia_{data_str}.csv", buf.getvalue())

        # Log de Auditoria
        if audit_log:
            log_str = "RELATÓRIO DE AUDITORIA (AUDIT TRAIL)\n"
            log_str += "=" * 40 + "\n\n"
            log_str += "\n".join(audit_log)
            zf.writestr(f"audit_{data_str}.log", log_str)

        # Log dos parâmetros da correção de distorção de lente
        if log_lente:
            zf.writestr(f"correcao_lente_{data_str}.log", log_lente)

        # Imagem original
        if imagem_original is not None:
            from PIL import Image
            img_pil = Image.fromarray((imagem_original * 255).astype(np.uint8))
            img_buf = io.BytesIO()
            img_pil.save(img_buf, format="PNG")
            img_buf.seek(0)
            zf.writestr("imagem_original.png", img_buf.read())
