library(shiny)
library(bslib)
library(bsicons)
library(dplyr)
library(ggplot2)
library(ggrepel)
library(maps)
library(magick)

source("code/01_read_data.R", local = TRUE, encoding = "UTF-8")
source("code/dados/auditoria_copas.R", local = TRUE, encoding = "UTF-8")
source("code/funcoes/selecoes.R", local = TRUE, encoding = "UTF-8")
source("code/modulos/desempenho_selecao.R", local = TRUE, encoding = "UTF-8")
source("code/modulos/sedes_jogos.R", local = TRUE, encoding = "UTF-8")
source("code/modulos/placares_copas.R", local = TRUE, encoding = "UTF-8")
source("code/modulos/gols_copas.R", local = TRUE, encoding = "UTF-8")
source("code/modulos/estreias_copas.R", local = TRUE, encoding = "UTF-8")

source("code/aba_utils.R", local = TRUE, encoding = "UTF-8")
source("code/aba_rivais.R", local = TRUE, encoding = "UTF-8")
source("code/aba_elo.R", local = TRUE, encoding = "UTF-8")

source("code/modulos/crescimento.R", local = TRUE, encoding = "UTF-8")
source("code/modulos/prorrogacao.R", local = TRUE, encoding = "UTF-8")

source("code/modulos/aba_6_podio.R", local = TRUE, encoding = "UTF-8")
source("code/modulos/publico_copas.R", local = TRUE, encoding = "UTF-8")

# O caminho explícito também atende ao atalho em code/arquivo_shiny.R.
pasta_bandeiras <- normalizePath("www/bandeiras", mustWork = TRUE)
addResourcePath("copas-bandeiras", pasta_bandeiras)

dados <- preparar_dados_copas()
dados_podio <- preparar_podio_copas(dados$worldcups, dados$wcmatches)
ui <- page_navbar(
  title = "Estatísticas das Copas do Mundo de Futebol: 1930-2018",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  header = tags$head(tags$style(HTML("
    .bslib-page-navbar > .navbar .navbar-brand {
      white-space: normal; height: auto; min-width: 0; line-height: 1.3;
    }
    @media (min-width: 768px) {
      .bslib-page-navbar > .navbar > .container-fluid {
        display: flex; flex-direction: column; align-items: stretch;
      }
      .bslib-page-navbar > .navbar .navbar-header,
      .bslib-page-navbar > .navbar .navbar-collapse {
        width: 100%; flex: none; min-width: 0;
      }
      .bslib-page-navbar > .navbar .navbar-nav {
        flex-wrap: nowrap; column-gap: 0.45rem; overflow-x: auto;
      }
      .bslib-page-navbar > .navbar .navbar-nav > li { flex: 0 0 auto; }
      .bslib-page-navbar > .navbar .navbar-nav .nav-link {
        font-size: clamp(0.75rem, 0.92vw, 0.9rem); white-space: nowrap;
        padding: 0.4rem 0; margin-bottom: 0;
      }
    }
  "))),
  desempenho_selecao_ui("desempenho", dados$wcmatches),
  sedes_jogos_ui("sedes"),
  gols_copas_ui("gols", dados$wcmatches),
  nav_panel("Carrasco e freguês", rivaisUI("rivais")),
  nav_panel("Ranking Elo e Glicko-2", eloUI("elo")),
  crescimentoUI("crescimento", dados$worldcups),
  prorrogacaoUI("prorrogacao", dados$worldcups),
  estreias_copas_ui("estreias", sort(dados$worldcups$year)),
  aba6_ui(dados$worldcups),
  publico_copas_ui("publico", dados$worldcups)
)

# Use rótulos curtos no menu e mantenha os nomes completos como valores das abas.
rotulos_menu <- c(
  "Países, cidades sedes e Jogos" = "Sedes e jogos",
  "Ranking Elo e Glicko-2" = "Elo e Glicko-2",
  "Seleções e jogos por edição" = "Seleções e jogos",
  "Estreias em Copas" = "Estreias"
)
ui <- htmltools::tagQuery(ui)$find(".navbar .navbar-nav > li > a")$each(function(link, i) {
  nome <- link$attribs[["data-value"]]
  rotulo <- if (nome %in% names(rotulos_menu)) rotulos_menu[[nome]] else nome
  link$attribs$title <- nome
  link$attribs[["aria-label"]] <- paste0(i, ". ", nome)
  link$children <- list(paste0(i, ". ", rotulo))
})$allTags()

server <- function(input, output, session) {
  desempenho_selecao_server("desempenho", dados$worldcups, dados$wcmatches, pasta_bandeiras)
  sedes_jogos_server("sedes", dados$worldcups, dados$wcmatches)
  gols_copas_server("gols", dados$worldcups, dados$wcmatches)
  rivaisServer("rivais", dados$wcmatches, traduzir_selecao, traduzir_fase)
  eloServer("elo", dados$wcmatches, traduzir_selecao, traduzir_fase)
  crescimentoServer("crescimento", dados$worldcups, dados$wcmatches)
  prorrogacaoServer("prorrogacao", dados$worldcups, dados$wcmatches)
  estreias_copas_server("estreias", dados$worldcups, dados$wcmatches)
  aba6_server(input, output, session, dados_podio)
  publico_copas_server("publico", dados$worldcups)
}

shinyApp(ui = ui, server = server)
