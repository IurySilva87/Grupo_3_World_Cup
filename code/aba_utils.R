# =============================================================================
# aba_utils.R — funções compartilhadas pelas abas "Carrasco e freguês" e
# "Ranking Elo" (code/aba_rivais.R e code/aba_elo.R)
# =============================================================================

library(dplyr)

# Paleta alinhada ao tema "flatly" usado no aplicativo
COR <- list(
  principal = "#2C3E50",  # azul-escuro (primary)
  apoio     = "#F39C12",  # laranja (warning)
  positivo  = "#18BC9C",  # verde (success)
  alerta    = "#E74C3C",  # vermelho (danger)
  neutro    = "#95A5A6",
  fundo     = "#ECF0F1"
)

# Número com vírgula decimal, para textos e tabelas em português
fmt <- function(x, d = 2) formatC(x, digits = d, format = "f", decimal.mark = ",", big.mark = ".")

# Tradução do DataTables para português
DT_PT <- list(url = "https://cdn.datatables.net/plug-ins/1.13.6/i18n/pt-BR.json")

# Tema ggplot comum às duas abas
tema_copa <- function() {
  ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      plot.title       = ggplot2::element_text(face = "bold", colour = COR$principal),
      legend.position  = "bottom"
    )
}

# CSS dos cartões de indicadores (KPIs)
css_copa <- function() {
  shiny::tags$style(shiny::HTML(sprintf("
    .copa-kpi { background:%s; border-left:5px solid %s; border-radius:8px;
                padding:10px 14px; margin-bottom:12px; min-height:92px; }
    .copa-kpi .valor  { font-size:1.5em; font-weight:700; color:%s; line-height:1.2; }
    .copa-kpi .rotulo { font-size:.85em; color:#555; }
    .copa-nota { font-size:.85em; color:#666; margin-top:6px; }
    .copa-slider-linha .form-group { margin-bottom:0; }
    .copa-tooltip .tooltip-inner { max-width:380px; text-align:left; font-size:.82rem; }
    .copa-placar { font-size:2em; font-weight:700; text-align:center; color:%s; padding:8px; }
  ", COR$fundo, COR$apoio, COR$principal, COR$principal)))
}

# Um cartão de indicador
kpi <- function(valor, rotulo, largura = 3) {
  shiny::column(largura, shiny::div(class = "copa-kpi",
    shiny::div(class = "valor", valor),
    shiny::div(class = "rotulo", rotulo)))
}

# Agrupamentos de seleções históricas usados nas abas que solicitam unificação.
unificar_selecoes <- function(time) {
  recode(time,
    "West Germany"          = "Germany",
    "Soviet Union"          = "Russia",
    "Czechoslovakia"        = "Czech Republic",
    "Yugoslavia"            = "Serbia",
    "FR Yugoslavia"         = "Serbia",
    "Serbia and Montenegro" = "Serbia"
  )
}

# Prepara a base de partidas (m_df) para as duas abas:
#   - cria os indicadores `penaltis` e `mata_mata` e a fase traduzida (`fase_pt`);
#   - opcionalmente unifica seleções sucessoras;
#   - traduz os nomes das seleções e do país-sede com a função do aplicativo.
preparar_partidas <- function(partidas, unificar = TRUE,
                              traduzir = identity, trad_fase = identity) {
  nomes <- function(x) {
    x <- as.character(x)
    if (unificar) x <- unificar_selecoes(x)
    traduzir(x)
  }
  partidas |>
    mutate(
      stage     = trimws(as.character(stage)),
      date      = as.Date(date),
      penaltis  = grepl("penalt", win_conditions),   # placar empatado, decidido nos pênaltis
      mata_mata = !grepl("^Group|Final Round", stage),
      fase_pt   = unname(trad_fase(stage)),
      across(c(home_team, away_team, winning_team, country), nomes)
    )
}
