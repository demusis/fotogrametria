# Changelog

Registro de alterações relevantes do aplicativo **Fotogrametria** (POLITEC-MT).

Datas e versões anteriores a 1.5.3 foram reconstruídas a partir do histórico Git
do repositório; entradas mais detalhadas começam em 1.5.3.

## [1.5.4] — 2026-12-07

### Adicionado

- **Log da correção de lente no ZIP de exportação**
  (`correcao_lente_AAAA-MM-DD.log`). Registra os coeficientes k1, k2, k3, p1 e
  p2, a origem do ajuste (manual ou otimização automática, com o número de
  linhas usadas e os coeficientes brutos do otimizador), o centro ótico, a
  distância focal adotada, o recorte, as dimensões de entrada e de saída e os
  textos sobrepostos. Os valores são capturados no momento em que a imagem é
  enviada da aba *Correção de Lente* para a fotogrametria, e um resumo também
  entra no log de auditoria. Quando a imagem é aberta diretamente de arquivo,
  o log informa que nenhuma correção foi aplicada na sessão.

### Corrigido

- **Aba exibida após o cálculo**: o aplicativo abria *Coordenadas* em vez de
  *Processamento* ao concluir a simulação.
- **Texto de metodologia no log de auditoria**: afirmava que a velocidade era
  extraída da inclinação da reta de Deming. O texto agora descreve o que o
  código faz — deslocamento por razão cruzada em cada iteração de Monte Carlo,
  dividido pelo intervalo de tempo perturbado; a regressão de Deming serve
  apenas para descrever a trajetória, alinhar os pontos e extrair o perfil de
  tons de cinza.
- **Resumo e gráfico da regressão passaram a usar Deming**. O painel
  *Resumo da Regressão*, o popup da reta sobre a imagem, a figura exportada e
  a seção "Regressão Ortogonal (Deming)" do relatório PDF usavam mínimos
  quadrados ordinários (`np.polyfit`), divergindo do processamento. O R²
  reportado é o quadrado da correlação de Pearson (mesmo valor de antes) e o
  AIC passou a ser calculado sobre os resíduos ortogonais.
- **Manual (`assets/ajuda.md`) atualizado**: abas Vídeo, Mesclar Imagens e
  Correção de Lente, filtros forenses, teste de Shapiro-Wilk, conteúdo atual
  da exportação e requisitos (FFmpeg, MiKTeX).

### Implicação para revisão de laudos

A velocidade, o deslocamento e seus intervalos de confiança **não mudam**: o
cálculo por razão cruzada não foi alterado. Mudam a equação da reta e o AIC
exibidos no resumo da regressão e no relatório PDF, que em versões anteriores
correspondiam a um ajuste por mínimos quadrados ordinários apresentado sob o
título de Deming.

---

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
