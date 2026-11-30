
# Bibliotecas

library(shiny)
library(bslib)
library(bsicons)
library(maps)
library(dplyr)
library(ggplot2)
library(ggrepel)
library(magick)



# Aba "Desempenho por seleção" do aplicativo Shiny

# Carregamento e correções da auditoria das Copas de 1930 a 2018
# O leitor do projeto carrega os CSVs de data/raw. As mudanças ocorrem em memória.

candidatas_raiz <- c(".", "..")
tem_leitor <- file.exists(file.path(candidatas_raiz, "code", "01_read_data.R"))
if (!any(tem_leitor)) {
  stop("Abra o projeto do RStudio ou execute o aplicativo a partir da pasta code.",
       call. = FALSE)
}
raiz_projeto <- normalizePath(candidatas_raiz[which(tem_leitor)[1L]],
                              winslash = "/", mustWork = TRUE)
source(file.path(raiz_projeto, "code", "01_read_data.R"), local = TRUE,
       encoding = "UTF-8")

aplicar_correcoes_copa <- function(dados, chaves, ajustes, arquivo) {
  linhas <- match(ajustes$chave, chaves)
  chaves_duplicadas <- unique(chaves[duplicated(chaves)])
  problema <- which(is.na(linhas) | ajustes$chave %in% chaves_duplicadas)
  if (length(problema)) {
    stop(sprintf("%s: chave ausente ou duplicada na auditoria (%s).",
                 arquivo, ajustes$chave[problema[1L]]), call. = FALSE)
  }
  
  # Valida a base recebida antes de aplicar qualquer mudança.
  campos <- unique(ajustes$campo)
  if (!all(campos %in% names(dados))) {
    stop(sprintf("%s: coluna esperada ausente na base (%s).", arquivo,
                 paste(setdiff(campos, names(dados)), collapse = ", ")), call. = FALSE)
  }
  for (campo in campos) {
    idx <- which(ajustes$campo == campo)
    atual <- as.character(dados[[campo]][linhas[idx]])
    atual[is.na(atual)] <- ""
    divergencia <- which(atual != ajustes$antes[idx])
    if (length(divergencia)) {
      i <- divergencia[1L]
      j <- idx[i]
      stop(sprintf("%s: valor inesperado para %s no campo %s. Esperado %s, encontrado %s.",
                   arquivo, ajustes$chave[j], campo,
                   encodeString(ajustes$antes[j], quote = '"'),
                   encodeString(atual[i], quote = '"')), call. = FALSE)
    }
  }
  
  for (campo in campos) {
    idx <- which(ajustes$campo == campo)
    novo <- ajustes$depois[idx]
    if (campo == "attendance") {
      novo <- as.integer(novo)
    }
    dados[[campo]][linhas[idx]] <- novo
  }
  dados
}

# Chaves das edições: ano.
# Chaves das partidas: ano | data | seleção da primeira coluna | adversário.
# As duas tabelas abaixo incorporam as 100 alterações da auditoria.
ler_ajustes_copa <- function(conteudo) {
  utils::read.delim(text = conteudo, colClasses = "character", quote = "",
                    na.strings = NULL, strip.white = FALSE)
}

wc_raw <- load_world_cup_data(file.path(raiz_projeto, "data", "raw"))

wc_df <- aplicar_correcoes_copa(
  wc_raw$worldcups, as.character(wc_raw$worldcups$year),
  ler_ajustes_copa(
    "chave	campo	antes	depois
1930	attendance	434000	590549
1934	attendance	395000	363000
1938	attendance	483000	375700
1950	attendance	1337000	1045246
1954	attendance	943000	768607
1958	attendance	868000	819810
1962	attendance	776000	893172
1966	attendance	1614677	1563135
1970	attendance	1673975	1603975
1974	attendance	1774022	1865753
1974	host	Germany	West Germany
1978	attendance	1610215	1545791
1982	attendance	1856277	2109723
1986	attendance	2407431	2394031
1990	attendance	2527348	2516215
1994	attendance	3568567	3587538
1998	attendance	2859234	2785100
2002	attendance	2724604	2705197
2006	attendance	3367000	3359439
2010	attendance	2167984	3178856
2014	attendance	3441450	3429873"),
  "worldcups.csv"
)

chaves_partidas <- with(wc_raw$wcmatches, paste(year, date, home_team, away_team, sep = "|"))
m_df <- aplicar_correcoes_copa(
  wc_raw$wcmatches, chaves_partidas,
  ler_ajustes_copa(
    "chave	campo	antes	depois
1934|1934-05-31|Italy|Spain	win_conditions		Draw after extra time (replay required)
1938|1938-06-04|Germany|Switzerland	win_conditions		Draw after extra time (replay required)
1938|1938-06-05|Cuba|Romania	win_conditions		Draw after extra time (replay required)
1938|1938-06-05|Hungary|Dutch West Indies	away_team	Dutch West Indies	Dutch East Indies
1938|1938-06-05|Hungary|Dutch West Indies	losing_team	Dutch West Indies	Dutch East Indies
1938|1938-06-12|Brazil|Czechoslovakia	win_conditions		Draw after extra time (replay required)
1954|1954-06-17|Belgium|England	win_conditions		Draw after extra time
1954|1954-06-19|Brazil|Yugoslavia	win_conditions		Draw after extra time
1974|1974-06-13|Brazil|Yugoslavia	country	Germany	West Germany
1974|1974-06-14|Zaire|Scotland	country	Germany	West Germany
1974|1974-06-14|East Germany|Australia	country	Germany	West Germany
1974|1974-06-14|West Germany|Chile	country	Germany	West Germany
1974|1974-06-15|Italy|Haiti	country	Germany	West Germany
1974|1974-06-15|Poland|Argentina	country	Germany	West Germany
1974|1974-06-15|Sweden|Bulgaria	country	Germany	West Germany
1974|1974-06-15|Uruguay|Netherlands	country	Germany	West Germany
1974|1974-06-18|Chile|East Germany	country	Germany	West Germany
1974|1974-06-18|West Germany|Australia	country	Germany	West Germany
1974|1974-06-18|Scotland|Brazil	country	Germany	West Germany
1974|1974-06-18|Yugoslavia|Zaire	country	Germany	West Germany
1974|1974-06-19|Argentina|Italy	country	Germany	West Germany
1974|1974-06-19|Bulgaria|Uruguay	country	Germany	West Germany
1974|1974-06-19|Haiti|Poland	country	Germany	West Germany
1974|1974-06-19|Netherlands|Sweden	country	Germany	West Germany
1974|1974-06-22|Australia|Chile	country	Germany	West Germany
1974|1974-06-22|Zaire|Brazil	country	Germany	West Germany
1974|1974-06-22|West Germany|East Germany	country	Germany	West Germany
1974|1974-06-22|Scotland|Yugoslavia	country	Germany	West Germany
1974|1974-06-23|Argentina|Haiti	country	Germany	West Germany
1974|1974-06-23|Bulgaria|Netherlands	country	Germany	West Germany
1974|1974-06-23|Poland|Italy	country	Germany	West Germany
1974|1974-06-23|Sweden|Uruguay	country	Germany	West Germany
1974|1974-06-26|Brazil|East Germany	country	Germany	West Germany
1974|1974-06-26|West Germany|Yugoslavia	country	Germany	West Germany
1974|1974-06-26|Netherlands|Argentina	country	Germany	West Germany
1974|1974-06-26|Sweden|Poland	country	Germany	West Germany
1974|1974-06-30|Argentina|Brazil	country	Germany	West Germany
1974|1974-06-30|East Germany|Netherlands	country	Germany	West Germany
1974|1974-06-30|West Germany|Sweden	country	Germany	West Germany
1974|1974-06-30|Poland|Yugoslavia	country	Germany	West Germany
1974|1974-07-03|Argentina|East Germany	country	Germany	West Germany
1974|1974-07-03|West Germany|Poland	country	Germany	West Germany
1974|1974-07-03|Netherlands|Brazil	country	Germany	West Germany
1974|1974-07-03|Sweden|Yugoslavia	country	Germany	West Germany
1974|1974-07-06|Brazil|Poland	country	Germany	West Germany
1974|1974-07-07|West Germany|Netherlands	country	Germany	West Germany
1994|1994-06-20|Brazil|Russia	city	Palo Alto	Stanford
1994|1994-06-22|United States|Colombia	stage	 Group A	Group A
1994|1994-06-24|Brazil|Cameroon	city	Palo Alto	Stanford
1994|1994-06-26|Switzerland|Colombia	city	Palo Alto	Stanford
1994|1994-06-28|Russia|Cameroon	city	Palo Alto	Stanford
1994|1994-07-04|United States|Brazil	city	Palo Alto	Stanford
1994|1994-07-10|Romania|Sweden	city	Palo Alto	Stanford
1998|1998-06-25|United States|Serbia	away_team	Serbia	FR Yugoslavia
1998|1998-06-25|United States|Serbia	winning_team	Serbia	FR Yugoslavia
2006|2006-06-11|Serbia|Netherlands	home_team	Serbia	Serbia and Montenegro
2006|2006-06-11|Serbia|Netherlands	losing_team	Serbia	Serbia and Montenegro
2006|2006-06-16|Argentina|Serbia	away_team	Serbia	Serbia and Montenegro
2006|2006-06-16|Argentina|Serbia	losing_team	Serbia	Serbia and Montenegro
2006|2006-06-21|Ivory Coast|Serbia	away_team	Serbia	Serbia and Montenegro
2006|2006-06-21|Ivory Coast|Serbia	losing_team	Serbia	Serbia and Montenegro
2006|2006-06-23|Switzerland|South Korea	stage	Group H	Group G
2006|2006-06-23|Ukraine|Tunisia	stage	Group G	Group H
2006|2006-06-26|Switzerland|Ukraine	win_conditions	Ukraine won in penalties (3- 0)	Ukraine won in penalties (3 - 0)
2010|2010-06-12|England|United States	city	Rustenburg	Phokeng
2010|2010-06-15|New Zealand|Slovakia	city	Rustenburg	Phokeng
2010|2010-06-19|Ghana|Australia	city	Rustenburg	Phokeng
2010|2010-06-22|Mexico|Uruguay	city	Rustenburg	Phokeng
2010|2010-06-24|Denmark|Japan	city	Rustenburg	Phokeng
2010|2010-06-26|United States|Ghana	city	Rustenburg	Phokeng
2014|2014-06-14|Ivory Coast|Japan	city	Recife	São Lourenço da Mata
2014|2014-06-18|Australia|Netherlands	city	Curitiba	Porto Alegre
2014|2014-06-20|Italy|Costa Rica	city	Recife	São Lourenço da Mata
2014|2014-06-23|Croatia|Mexico	city	Recife	São Lourenço da Mata
2014|2014-06-26|United States|Germany	city	Recife	São Lourenço da Mata
2014|2014-06-29|Costa Rica|Greece	city	Recife	São Lourenço da Mata
2018|2018-06-26|Iceland|Croatia	stage	Group D 	Group D
2018|2018-07-01|Croatia|Denmark	win_conditions	Croatia won in penalties (3- 2)	Croatia won in penalties (3 - 2)
2018|2018-07-03|Colombia|England	win_conditions	England won in penalties (4 -3)	England won in penalties (4 - 3)"),
  "wcmatches.csv"
)
m_df$stage <- trimws(as.character(m_df$stage))

traduzir_selecao <- function(x) {
  mapa <- c(
    "Algeria" = "Argélia",
    "Angola" = "Angola",
    "Argentina" = "Argentina",
    "Australia" = "Austrália",
    "Austria" = "Áustria",
    "Belgium" = "Bélgica",
    "Bolivia" = "Bolívia",
    "Bosnia and Herzegovina" = "Bósnia e Herzegovina",
    "Brazil" = "Brasil",
    "Bulgaria" = "Bulgária",
    "Cameroon" = "Camarões",
    "Canada" = "Canadá",
    "Chile" = "Chile",
    "China PR" = "China",
    "Colombia" = "Colômbia",
    "Costa Rica" = "Costa Rica",
    "Croatia" = "Croácia",
    "Cuba" = "Cuba",
    "Czech Republic" = "República Tcheca",
    "Czechoslovakia" = "Tchecoslováquia",
    "Denmark" = "Dinamarca",
    "Dutch East Indies" = "Índias Orientais Holandesas",
    "Ecuador" = "Equador",
    "Egypt" = "Egito",
    "El Salvador" = "El Salvador",
    "England" = "Inglaterra",
    "France" = "França",
    "Germany" = "Alemanha",
    "East Germany" = "Alemanha Oriental",
    "Germany DR" = "Alemanha Oriental",
    "Ghana" = "Gana",
    "Greece" = "Grécia",
    "Haiti" = "Haiti",
    "Honduras" = "Honduras",
    "Hungary" = "Hungria",
    "Iceland" = "Islândia",
    "Iran" = "Irã",
    "Iraq" = "Iraque",
    "Israel" = "Israel",
    "Italy" = "Itália",
    "Ivory Coast" = "Costa do Marfim",
    "Jamaica" = "Jamaica",
    "Japan" = "Japão",
    "Kuwait" = "Kuwait",
    "Mexico" = "México",
    "Morocco" = "Marrocos",
    "Netherlands" = "Países Baixos",
    "New Zealand" = "Nova Zelândia",
    "Nigeria" = "Nigéria",
    "North Korea" = "Coreia do Norte",
    "Northern Ireland" = "Irlanda do Norte",
    "Norway" = "Noruega",
    "Panama" = "Panamá",
    "Paraguay" = "Paraguai",
    "Peru" = "Peru",
    "Poland" = "Polônia",
    "Portugal" = "Portugal",
    "Republic of Ireland" = "Irlanda",
    "FR Yugoslavia" = "RF da Iugoslávia",
    "Romania" = "Romênia",
    "Russia" = "Rússia",
    "Saudi Arabia" = "Arábia Saudita",
    "Scotland" = "Escócia",
    "Senegal" = "Senegal",
    "Serbia" = "Sérvia",
    "Serbia and Montenegro" = "Sérvia e Montenegro",
    "Slovakia" = "Eslováquia",
    "Slovenia" = "Eslovênia",
    "South Africa" = "África do Sul",
    "South Korea" = "Coreia do Sul",
    "Soviet Union" = "União Soviética",
    "Spain" = "Espanha",
    "Sweden" = "Suécia",
    "Switzerland" = "Suíça",
    "Togo" = "Togo",
    "Trinidad and Tobago" = "Trinidad e Tobago",
    "Tunisia" = "Tunísia",
    "Turkey" = "Turquia",
    "Ukraine" = "Ucrânia",
    "United Arab Emirates" = "Emirados Árabes Unidos",
    "United States" = "Estados Unidos",
    "Uruguay" = "Uruguai",
    "Wales" = "País de Gales",
    "West Germany" = "Alemanha Ocidental",
    "Yugoslavia" = "Iugoslávia",
    "Zaire" = "Zaire"
  )
  out <- unname(mapa[x])
  out[is.na(out)] <- x[is.na(out)]
  out
}

url_bandeira_selecao <- function(selecao) {
  valores <- c(
    "Algeria" = "dz",
    "Angola" = "ao",
    "Argentina" = "ar",
    "Australia" = "au",
    "Austria" = "at",
    "Belgium" = "be",
    "Bolivia" = "bo",
    "Bosnia and Herzegovina" = "ba",
    "Brazil" = "br",
    "Bulgaria" = "bg",
    "Cameroon" = "cm",
    "Canada" = "ca",
    "Chile" = "cl",
    "China PR" = "cn",
    "Colombia" = "co",
    "Costa Rica" = "cr",
    "Croatia" = "hr",
    "Cuba" = "cu",
    "Czech Republic" = "cz",
    "Denmark" = "dk",
    "Ecuador" = "ec",
    "Egypt" = "eg",
    "El Salvador" = "sv",
    "England" = "gb-eng",
    "France" = "fr",
    "Germany" = "de",
    "Ghana" = "gh",
    "Greece" = "gr",
    "Haiti" = "ht",
    "Honduras" = "hn",
    "Hungary" = "hu",
    "Iceland" = "is",
    "Iran" = "ir",
    "Iraq" = "iq",
    "Israel" = "il",
    "Italy" = "it",
    "Ivory Coast" = "ci",
    "Jamaica" = "jm",
    "Japan" = "jp",
    "Kuwait" = "kw",
    "Mexico" = "mx",
    "Morocco" = "ma",
    "Netherlands" = "nl",
    "New Zealand" = "nz",
    "Nigeria" = "ng",
    "North Korea" = "kp",
    "Northern Ireland" = "gb-nir",
    "Norway" = "no",
    "Panama" = "pa",
    "Paraguay" = "py",
    "Peru" = "pe",
    "Poland" = "pl",
    "Portugal" = "pt",
    "Republic of Ireland" = "ie",
    "Romania" = "ro",
    "Russia" = "ru",
    "Saudi Arabia" = "sa",
    "Scotland" = "gb-sct",
    "Senegal" = "sn",
    "Serbia" = "rs",
    "Slovakia" = "sk",
    "Slovenia" = "si",
    "South Africa" = "za",
    "South Korea" = "kr",
    "Spain" = "es",
    "Sweden" = "se",
    "Switzerland" = "ch",
    "Togo" = "tg",
    "Trinidad and Tobago" = "tt",
    "Tunisia" = "tn",
    "Turkey" = "tr",
    "Ukraine" = "ua",
    "United Arab Emirates" = "ae",
    "United States" = "us",
    "Uruguay" = "uy",
    "Wales" = "gb-wls",
    "West Germany" = "de",
    "Soviet Union" = "https://commons.wikimedia.org/wiki/Special:FilePath/Flag_of_the_Soviet_Union.svg",
    "Czechoslovakia" = "https://commons.wikimedia.org/wiki/Special:FilePath/Flag_of_Czechoslovakia.svg",
    "Yugoslavia" = "https://commons.wikimedia.org/wiki/Special:FilePath/Flag_of_SFR_Yugoslavia.svg",
    "FR Yugoslavia" = "https://commons.wikimedia.org/wiki/Special:FilePath/Flag_of_Serbia_and_Montenegro_(1992%E2%80%932006).svg",
    "Serbia and Montenegro" = "https://commons.wikimedia.org/wiki/Special:FilePath/Flag_of_Serbia_and_Montenegro_(1992%E2%80%932006).svg",
    "Dutch East Indies" = "https://flagcdn.com/w160/id.png",
    "East Germany" = "https://upload.wikimedia.org/wikipedia/commons/a/a1/Flag_of_East_Germany.svg",
    "Zaire" = "https://commons.wikimedia.org/wiki/Special:FilePath/Flag_of_Zaire.svg"
  )
  
  val <- unname(valores[selecao])
  if (is.na(val) || !nzchar(val)) {
    return(NULL)
  }
  if (grepl("^https?://", val)) {
    return(val)
  }
  paste0("https://flagcdn.com/w160/", val, ".png")
}

selecoes_originais <- sort(unique(c(m_df$home_team, m_df$away_team)))
selecoes_pt <- traduzir_selecao(selecoes_originais)
choices_selecao <- setNames(selecoes_originais, selecoes_pt)

colocacao_selecao_ano <- function(selecao, ano) {
  linha_wc <- wc_df[wc_df$year == ano, , drop = FALSE]
  participou_jogos <- any(
    (m_df$year == ano) & (m_df$home_team == selecao | m_df$away_team == selecao)
  )
  colocacao_top4 <- NA_character_
  if (nrow(linha_wc) > 0) {
    if (identical(linha_wc$winner[1], selecao)) colocacao_top4 <- "Campeão"
    else if (identical(linha_wc$second[1], selecao)) colocacao_top4 <- "Vice-campeão"
    else if (identical(linha_wc$third[1], selecao)) colocacao_top4 <- "3º lugar"
    else if (identical(linha_wc$fourth[1], selecao)) colocacao_top4 <- "4º lugar"
  }
  if (!participou_jogos && is.na(colocacao_top4)) {
    return(list(participou = FALSE, colocacao = "Não participou", destaque = "ausente"))
  }
  rot_col <- if (!is.na(colocacao_top4)) colocacao_top4 else "Participou (fora do top 4)"
  destaque_tipo <- if (!is.na(colocacao_top4)) colocacao_top4 else "participou"
  list(participou = TRUE, colocacao = rot_col, destaque = destaque_tipo)
}

calcular_desempenho <- function(selecao) {
  sub_m <- m_df[(m_df$home_team == selecao) | (m_df$away_team == selecao), , drop = FALSE]
  partidas <- nrow(sub_m)
  vitorias <- sum(sub_m$winning_team == selecao, na.rm = TRUE)
  derrotas <- sum(sub_m$losing_team == selecao, na.rm = TRUE)
  empates <- sum(sub_m$outcome == "D", na.rm = TRUE)
  
  gols_pro <- sum(ifelse(sub_m$home_team == selecao, sub_m$home_score, sub_m$away_score), na.rm = TRUE)
  gols_contra <- sum(ifelse(sub_m$home_team == selecao, sub_m$away_score, sub_m$home_score), na.rm = TRUE)
  
  anos_jogados <- unique(sub_m$year)
  anos_top4 <- wc_df$year[
    wc_df$winner == selecao | wc_df$second == selecao |
      wc_df$third == selecao | wc_df$fourth == selecao
  ]
  total_participacoes <- length(unique(c(anos_jogados, anos_top4)))
  
  data.frame(
    "Seleção" = traduzir_selecao(selecao),
    "Participações" = as.integer(total_participacoes),
    "Partidas" = as.integer(partidas),
    "Vitórias" = as.integer(vitorias),
    "Empates" = as.integer(empates),
    "Derrotas" = as.integer(derrotas),
    "Gols pró" = as.integer(gols_pro),
    "Gols contra" = as.integer(gols_contra),
    "Saldo de gols" = as.integer(gols_pro - gols_contra),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

decadas_lista <- lapply(seq(1930, 2010, by = 10), function(d) {
  anos_d <- sort(wc_df$year[wc_df$year >= d & wc_df$year <= d + 9])
  list(
    inicio = d,
    rotulo = paste0(d, " a ", d + 9),
    anos = anos_d
  )
})


# Interface do usuário (UI) do aplicativo Shiny (Painel Desempenho das seleções)

ui <- page_navbar(
  title = "Estatísticas das Copas do Mundo de Futebol: 1930-2018",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  nav_panel(
    title = "Desempenho por seleção",
    layout_sidebar(
      sidebar = sidebar(
        width = 270,
        selectInput(
          inputId = "selecao_escolhida",
          label = "Selecione a seleção:",
          choices = choices_selecao,
          selected = if ("Brazil" %in% selecoes_originais) "Brazil" else selecoes_originais[1]
        ),
        value_box(
          title = div(style = "text-align: center; width: 100%;", "Participações totais"),
          value = div(style = "text-align: center; width: 100%;", textOutput("total_participacoes_box", inline = TRUE)),
          showcase = bsicons::bs_icon("trophy", size = "1.75rem"),
          showcase_layout = "left center",
          fill = FALSE
        ),
        card(
          fill = FALSE,
          class = "mt-2 text-center",
          card_body(
            style = "padding: 0.9rem;",
            uiOutput("bandeira_selecao_ui")
          )
        )
      ),
      card(
        fill = FALSE,
        card_header("Histórico de desempeho em todas as participações"),
        card_body(
          style = "overflow-x: auto; padding: 0.85rem;",
          div(
            style = "font-size: 0.95rem; white-space: nowrap; font-variant-numeric: tabular-nums;",
            tags$style(HTML("
              #tabela_desempenho th:not(:first-child),
              #tabela_desempenho td:not(:first-child) {
                text-align: center !important;
                vertical-align: middle;
              }
              #tabela_desempenho th:first-child,
              #tabela_desempenho td:first-child {
                text-align: left !important;
                vertical-align: middle;
              }
            ")),
            tableOutput("tabela_desempenho")
          )
        )
      ),
      card(
        fill = FALSE,
        card_header("Jogos disputados e colocação por edição da Copa"),
        card_body(
          style = "padding: 0.85rem;",
          plotOutput("grafico_desempenho_edicoes", height = "460px")
        )
      )
    )
  ),
  
  # Interface do usuário (UI) do aplicativo Shiny (Painel País sede e público)
  
  nav_panel(
    "Países, cidades sedes e Jogos",
    layout_sidebar(
      sidebar = sidebar(
        width = 280,
        selectInput(
          "edicao_sede",
          "Edição da Copa (Ano - País-Sede):",
          choices = c("Não selecionado" = "NAO_SELECIONADO"),
          selected = "NAO_SELECIONADO"
        ),
        uiOutput("bandeiras_sede_ui"),
        hr(),
        p(strong("Filtrar por Cidade-Sede:"), class = "mb-1"),
        div(
          style = "max-height: 380px; overflow-y: auto;",
          radioButtons(
            "cidade_sede_filtro",
            label = NULL,
            choices = c("Todas as cidades" = "TODAS"),
            selected = "TODAS"
          )
        )
      ),
      
      layout_columns(
        col_widths = c(3, 2, 2, 2, 3),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 1.00rem; font-weight: 500; opacity: 0.85;",
            "Público Total na edição da Copa"
          ),
          value = div(
            style = "text-align: center; width: 100%; font-size: 2.5rem; font-weight: 700; line-height: 1.15;",
            textOutput("kpi_publico_edicao")
          ),
          showcase = bs_icon("people-fill"),
          theme = "primary",
          max_height = "120px"
        ),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 1.0rem; font-weight: 500; opacity: 0.85;",
            "Total de Jogos"
          ),
          value = div(
            style = "text-align: center; width: 100%; font-size: 2.5rem; font-weight: 700; line-height: 1.15;",
            textOutput("kpi_total_jogos")
          ),
          theme = "secondary",
          max_height = "120px"
        ),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 1.0rem; font-weight: 500; opacity: 0.85;",
            "Total de Seleções"
          ),
          value = div(
            style = "text-align: center; width: 100%; font-size: 2.5rem; font-weight: 700; line-height: 1.15;",
            textOutput("kpi_total_selecoes")
          ),
          theme = "secondary",
          max_height = "120px"
        ),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 1.0rem; font-weight: 500; opacity: 0.85;",
            "Número de Sedes"
          ),
          value = div(
            style = "text-align: center; width: 100%; font-size: 2.5rem; font-weight: 700; line-height: 1.15;",
            textOutput("kpi_num_sedes")
          ),
          theme = "secondary",
          max_height = "120px"
        ),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 1.00rem; font-weight: 500; opacity: 0.85;",
            textOutput("titulo_kpi_cidade")
          ),
          value = div(
            style = "text-align: center; width: 100%; line-height: 1.0;",
            div(textOutput("kpi_publico_cidade"), style = "font-size: 2.5rem; font-weight: 700;"),
            div(textOutput("sub_kpi_cidade"), style = "font-size: 1.0rem; opacity: 0.85; margin-top: 2px;")
          ),
          showcase = bs_icon("geo-alt-fill"),
          theme = "info",
          max_height = "120px"
        )
      ),
      
      layout_columns(
        col_widths = c(6, 6),
        card(
          full_screen = TRUE,
          card_header("Mapa das Cidades-Sede"),
          card_body(
            style = "padding: 0; 
                     height: 460px;",
            plotOutput("mapa_sedes", 
                       height = "100%",
                       width = "100%")
          )
        ),
        card(
          card_header("Partidas, Fases e Placares"),
          div(
            style = "max-height: 460px; overflow-y: auto;",
            tableOutput("tabela_jogos_sede")
          )
        )
      )
    )
  ),
  
  # Interface do usuário (UI) do aplicativo Shiny (Desempenho das seleções por copa)
  
  nav_panel(
    "Gols em Copas",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 290,
        selectInput(
          inputId = "edicao_gols",
          label = "Edição da Copa (Ano - País-Sede):",
          choices = NULL
        ),
        uiOutput("bandeiras_gols_ui"),
        hr(),
        p(strong("Selecione uma Seleção:"), class = "mb-1"),
        div(
          style = "max-height: 360px; overflow-y: auto;",
          radioButtons(
            inputId = "selecao_gols_filtro",
            label = NULL,
            choices = c("A carregar..." = ""),
            selected = ""
          )
        )
      ),
      
      card(
        full_screen = TRUE,
        card_header("Evolução dos gols por jogo nas Copas"),
        card_body(
          tags$details(
            class = "mb-3 border-bottom pb-3",
            tags$summary(class = "fw-semibold text-primary", "Como ler este gráfico?"),
            tags$ul(
              class = "mb-0 mt-2",
              tags$li(tags$strong("Linha ou ponto verde — média. "),
                      "É o total de gols da Copa dividido pelo número de jogos."),
              tags$li(tags$strong("Traço dentro da caixa — mediana. "),
                      "É o valor do meio quando os jogos são ordenados pela quantidade de gols."),
              tags$li(tags$strong("Caixa azul — faixa central. "),
                      "Mostra onde ficaram os 50% centrais dos resultados, em número de gols por partida."),
              tags$li(tags$strong("Pontos cinza — placares atípicos. "),
                      "São jogos com quantidade de gols bem distante da faixa central daquela Copa.")
            )
          ),
          plotOutput("grafico_media_gols", height = "380px"),
          radioButtons(
            "modo_media_gols", "Exibição",
            choices = c("Até a edição" = "progressivo", "Só esta edição" = "individual"),
            selected = "progressivo", inline = TRUE
          ),
          local({
            anos <- sort(unique(as.integer(m_df$year)))
            primeiro_ano <- anos[1]
            div(
              div(
                class = "d-flex justify-content-between align-items-baseline mb-1",
                tags$label(`for` = "deslizar_media_gols", "Edição da Copa"),
                tags$output(id = "ano_visivel_media_gols", `for` = "deslizar_media_gols",
                            class = "fw-semibold", primeiro_ano)
              ),
              tags$input(
                id = "deslizar_media_gols", class = "form-range", type = "range",
                min = 0, max = length(anos) - 1L, step = 1, value = 0,
                `data-anos` = paste(anos, collapse = ","),
                `aria-valuetext` = paste("Copa de", primeiro_ano),
                oninput = paste(
                  "const ano = Number(this.dataset.anos.split(',')[Number(this.value)]);",
                  "document.getElementById('ano_visivel_media_gols').value = ano;",
                  "this.setAttribute('aria-valuetext', 'Copa de ' + ano);",
                  "Shiny.setInputValue('edicao_media_gols', ano);"
                )
              ),
              div(
                class = "d-flex justify-content-between small text-muted mb-2",
                `aria-hidden` = "true",
                span(primeiro_ano), span(tail(anos, 1))
              )
            )
          }),
          div(role = "status", textOutput("resumo_media_gols"))
        ),
        card_footer("Gols no tempo regulamentar e na prorrogação. Cobranças da disputa por pênaltis ficam fora da contagem.")
      ),
      
      # Linha 1: 2 cards fixos da edição (Total de Gols e Média de Gols por Jogo)
      
      layout_columns(
        col_widths = c(6, 6),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 0.80rem; font-weight: 600;",
            "Total de Gols da Copa"
          ),
          value = div(
            style = "text-align: center; width: 100%; font-size: 1.6rem; font-weight: 700; line-height: 1.15;",
            textOutput("kpi_total_gols_copa")
          ),
          showcase = bs_icon("trophy-fill"),
          theme = "primary",
          max_height = "95px"
        ),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 0.80rem; font-weight: 600;",
            "Média de Gols por Jogo"
          ),
          value = div(
            style = "text-align: center; width: 100%; font-size: 1.6rem; font-weight: 700; line-height: 1.15;",
            textOutput("kpi_media_gols_jogo")
          ),
          showcase = bs_icon("bar-chart-fill"),
          theme = "info",
          max_height = "95px"
        )
      ),
      
      # Linha 2: 4 cards filtrados pela seleção clicada na edição
      
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 0.78rem; font-weight: 600;",
            "Gols Marcados"
          ),
          value = div(
            style = "text-align: center; width: 100%; font-size: 1.5rem; font-weight: 700; line-height: 1.15;",
            textOutput("kpi_gols_marcados")
          ),
          showcase = bs_icon("plus-circle-fill"),
          theme = "success",
          max_height = "95px"
        ),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 0.78rem; font-weight: 600;",
            "Gols Sofridos"
          ),
          value = div(
            style = "text-align: center; width: 100%; font-size: 1.5rem; font-weight: 700; line-height: 1.15;",
            textOutput("kpi_gols_sofridos")
          ),
          showcase = bs_icon("dash-circle-fill"),
          theme = "danger",
          max_height = "95px"
        ),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 0.78rem; font-weight: 600;",
            "Saldo de Gols"
          ),
          value = div(
            style = "text-align: center; width: 100%; font-size: 1.5rem; font-weight: 700; line-height: 1.15;",
            textOutput("kpi_saldo_gols")
          ),
          showcase = bs_icon("arrows-expand"),
          theme = "secondary",
          max_height = "95px"
        ),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 0.78rem; font-weight: 600;",
            "Posição Final"
          ),
          value = div(
            style = "text-align: center; width: 100%; font-size: 1.5rem; font-weight: 700; line-height: 1.15;",
            textOutput("kpi_posicao_final")
          ),
          showcase = bs_icon("award-fill"),
          theme = "warning",
          max_height = "95px"
        )
      ),
      
      card(
        full_screen = TRUE,
        card_header("Placar jogo a jogo"),
        div(
          style = "width: 100%; max-width: 1120px; margin-inline: auto;",
          plotOutput("grafico_gols_partidas", height = "375px")
        ),
        card_footer("Placar até o fim da partida, incluindo a prorrogação.")
      ),
      card(
        full_screen = TRUE,
        card_header("Classificação na edição"),
        div(
          style = "max-height: 430px; overflow-y: auto;",
          tableOutput("tabela_posicoes_edicao")
        )
      )
    )
  ))

# Servidor do aplicativo Shiny

## Traduçao dos nomes dos países sedes para português

traduzir_pais_sede <- function(host_str) {
  mapa_sedes <- c(
    "Uruguay" = "Uruguai",
    "Italy" = "Itália",
    "France" = "França",
    "Brazil" = "Brasil",
    "Switzerland" = "Suíça",
    "Sweden" = "Suécia",
    "Chile" = "Chile",
    "England" = "Inglaterra",
    "Mexico" = "México",
    "Germany" = "Alemanha",
    "Germany FR" = "Alemanha Ocidental",
    "Argentina" = "Argentina",
    "Spain" = "Espanha",
    "USA" = "Estados Unidos",
    "United States" = "Estados Unidos",
    "South Korea" = "Coreia do Sul",
    "Japan" = "Japão",
    "South Africa" = "África do Sul",
    "Russia" = "Rússia"
  )
  
  vapply(host_str, function(item) {
    if (is.na(item) || item == "") return(item)
    partes <- trimws(strsplit(item, ",")[[1]])
    partes_pt <- ifelse(partes %in% names(mapa_sedes), mapa_sedes[partes], traduzir_selecao(partes))
    paste(partes_pt, collapse = ", ")
  }, character(1))
}

traduzir_fase <- function(fase_vec) {
  mapa_fases <- c(
    "Group stage" = "Fase de Grupos",
    "Group A" = "Grupo A",
    "Group B" = "Grupo B",
    "Group C" = "Grupo C",
    "Group D" = "Grupo D",
    "Group E" = "Grupo E",
    "Group F" = "Grupo F",
    "Group G" = "Grupo G",
    "Group H" = "Grupo H",
    "Round of 16" = "Oitavas de Final",
    "Quarterfinals" = "Quartas de Final",
    "Quarter-finals" = "Quartas de Final",
    "Semifinals" = "Semifinal",
    "Semi-finals" = "Semifinal",
    "Third place match" = "Disputa do 3º Lugar",
    "Third-place match" = "Disputa do 3º Lugar",
    "Match for third place" = "Disputa do 3º Lugar",
    "Final" = "Final"
  )
  
  vapply(fase_vec, function(f) {
    if (is.na(f) || trimws(f) == "") return(f)
    f_clean <- trimws(f)
    if (f_clean %in% names(mapa_fases)) unname(mapa_fases[f_clean]) else f_clean
  }, character(1))
}

traduzir_condicao_vitoria <- function(cond_vec) {
  vapply(cond_vec, function(txt) {
    if (is.na(txt) || trimws(txt) == "") return("")
    res <- trimws(txt)
    if (res == "Draw after extra time (replay required)") {
      return("Empate após prorrogação, com jogo de desempate")
    }
    if (res == "Draw after extra time") {
      return("Empate após prorrogação")
    }
    
    res <- sub(
      "^(.+?)\\s+won\\s+(?:in|on)\\s+penalties\\s*\\(([^)]+)\\)$",
      "\\1 venceu nos pênaltis (\\2)",
      res,
      ignore.case = TRUE
    )
    
    res <- sub(
      "^(.+?)\\s+won\\s+(?:in|on)\\s+penalties$",
      "\\1 venceu nos pênaltis",
      res,
      ignore.case = TRUE
    )
    
    res <- sub(
      "^(.+?)\\s+won\\s+(?:in\\s+AET|after\\s+extra\\s+time)$",
      "\\1 venceu na prorrogação",
      res,
      ignore.case = TRUE
    )
    
    m <- regexec("^(.+?)\\s+venceu\\s+(.*)$", res)
    partes <- regmatches(res, m)[[1]]
    if (length(partes) == 3) {
      time_pt <- traduzir_selecao(partes[2])
      res <- paste0(time_pt, " venceu ", partes[3])
    }
    
    res
  }, character(1))
}


server <- function(input, output, session) {
  
  # Aba 1 - Desempenho por seleção
  
  resumo_sel <- reactive({
    req(input$selecao_escolhida)
    calcular_desempenho(input$selecao_escolhida)
  })
  
  output$total_participacoes_box <- renderText({
    resumo_sel()[["Participações"]][1]
  })
  
  output$tabela_desempenho <- renderTable({
    resumo_sel()
  }, striped = TRUE, hover = TRUE, bordered = TRUE, align = "lcccccccc", digits = 0)
  
  output$bandeira_selecao_ui <- renderUI({
    req(input$selecao_escolhida)
    sel <- input$selecao_escolhida
    nome_pt <- traduzir_selecao(sel)
    url_img <- url_bandeira_selecao(sel)
    
    if (!is.null(url_img)) {
      tagList(
        tags$div(
          class = "small text-muted mb-2",
          "Bandeira da seleção"
        ),
        tags$img(
          src = url_img,
          alt = paste("Bandeira de", nome_pt),
          style = "display: block; margin: 0 auto; width: 120px; height: auto; border-radius: 6px; border: 1px solid #dee2e6; box-shadow: 0 2px 6px rgba(0,0,0,0.08);"
        ),
        tags$div(
          class = "fw-semibold mt-2",
          nome_pt
        )
      )
    } else {
      tagList(
        tags$div(
          class = "small text-muted mb-1",
          "Seleção histórica"
        ),
        tags$div(
          class = "fw-semibold",
          nome_pt
        ),
        tags$div(
          class = "small text-muted mt-1",
          "Bandeira oficial atual não mapeada"
        )
      )
    }
  })
  
  posicao_selecao_edicao <- function(selecao, ano) {
    linha_wc <- wc_df[wc_df$year == ano, , drop = FALSE]
    if (nrow(linha_wc) > 0) {
      if (identical(linha_wc$winner[1], selecao)) return(1L)
      if (identical(linha_wc$second[1], selecao)) return(2L)
      if (identical(linha_wc$third[1], selecao)) return(3L)
      if (identical(linha_wc$fourth[1], selecao)) return(4L)
    }
    
    sub_ano <- m_df[m_df$year == ano, , drop = FALSE]
    if (nrow(sub_ano) == 0) return(NA_integer_)
    
    times <- unique(c(sub_ano$home_team, sub_ano$away_team))
    times <- times[!is.na(times) & nzchar(times)]
    if (!(selecao %in% times)) return(NA_integer_)
    
    metricas <- lapply(times, function(tm) {
      jogos_tm <- sub_ano[(sub_ano$home_team == tm) | (sub_ano$away_team == tm), , drop = FALSE]
      n_j <- nrow(jogos_tm)
      vit <- sum(jogos_tm$winning_team == tm, na.rm = TRUE)
      emp <- sum(jogos_tm$outcome == "D", na.rm = TRUE)
      pts <- vit * 3L + emp
      gp <- sum(ifelse(jogos_tm$home_team == tm, jogos_tm$home_score, jogos_tm$away_score), na.rm = TRUE)
      gc <- sum(ifelse(jogos_tm$home_team == tm, jogos_tm$away_score, jogos_tm$home_score), na.rm = TRUE)
      sg <- gp - gc
      
      podio_fixo <- NA_integer_
      if (nrow(linha_wc) > 0) {
        if (identical(linha_wc$winner[1], tm)) podio_fixo <- 1L
        else if (identical(linha_wc$second[1], tm)) podio_fixo <- 2L
        else if (identical(linha_wc$third[1], tm)) podio_fixo <- 3L
        else if (identical(linha_wc$fourth[1], tm)) podio_fixo <- 4L
      }
      
      data.frame(
        time = tm,
        podio_fixo = podio_fixo,
        n_jogos = n_j,
        pts = pts,
        sg = sg,
        gp = gp,
        stringsAsFactors = FALSE
      )
    })
    
    df_tab <- do.call(rbind, metricas)
    df_tab <- df_tab[order(
      ifelse(is.na(df_tab$podio_fixo), 999L, df_tab$podio_fixo),
      -df_tab$n_jogos,
      -df_tab$pts,
      -df_tab$sg,
      -df_tab$gp,
      df_tab$time
    ), , drop = FALSE]
    
    idx <- which(df_tab$time == selecao)
    if (length(idx) == 0) return(NA_integer_)
    as.integer(idx[1])
  }
  
  obter_grob_bandeira <- function(url_img) {
    if (is.null(url_img) || !nzchar(url_img)) return(NULL)
    
    if (requireNamespace("magick", quietly = TRUE)) {
      img <- tryCatch(magick::image_read(url_img), error = function(e) NULL)
      if (!is.null(img)) {
        img <- magick::image_background(img, "none")
        return(grid::rasterGrob(as.raster(img), interpolate = TRUE))
      }
    }
    
    if (grepl("\\.png(\\?.*)?$", url_img, ignore.case = TRUE) && requireNamespace("png", quietly = TRUE)) {
      tmp_png <- tempfile(fileext = ".png")
      ok <- tryCatch({
        utils::download.file(url_img, destfile = tmp_png, mode = "wb", quiet = TRUE)
        TRUE
      }, error = function(e) FALSE)
      if (ok && file.exists(tmp_png)) {
        arr <- tryCatch(png::readPNG(tmp_png), error = function(e) NULL)
        unlink(tmp_png)
        if (!is.null(arr)) {
          return(grid::rasterGrob(arr, interpolate = TRUE))
        }
      }
    }
    NULL
  }
  
  output$grafico_desempenho_edicoes <- renderPlot({
    req(input$selecao_escolhida)
    sel <- input$selecao_escolhida
    nome_pt <- traduzir_selecao(sel)
    anos_copa <- sort(unique(wc_df$year))
    
    df_plot <- do.call(rbind, lapply(anos_copa, function(ano) {
      sub_j <- m_df[(m_df$year == ano) & ((m_df$home_team == sel) | (m_df$away_team == sel)), , drop = FALSE]
      n_jogos <- nrow(sub_j)
      pos_num <- posicao_selecao_edicao(sel, ano)
      rotulo_pos <- if (n_jogos > 0 && !is.na(pos_num)) {
        paste0(pos_num, "º posição")
      } else {
        NA_character_
      }
      
      data.frame(
        ano = ano,
        ano_fator = factor(ano, levels = as.character(anos_copa)),
        jogos = as.integer(n_jogos),
        rotulo_pos = rotulo_pos,
        stringsAsFactors = FALSE
      )
    }))
    
    df_participou <- df_plot[df_plot$jogos > 0, , drop = FALSE]
    max_y <- max(c(df_plot$jogos, 1), na.rm = TRUE)
    limite_sup_y <- max_y + 1.15
    
    p <- ggplot(df_plot, aes(x = ano_fator, y = jogos)) +
      geom_hline(
        yintercept = seq(0, ceiling(max_y), by = 1),
        color = "#e9ecef",
        linewidth = 0.5
      ) +
      geom_blank(aes(y = limite_sup_y))
    
    if (nrow(df_participou) > 0) {
      grob_bandeira <- obter_grob_bandeira(url_bandeira_selecao(sel))
      largura_bandeira <- 0.52
      altura_bandeira <- max(0.32, limite_sup_y * 0.065)
      
      if (!is.null(grob_bandeira)) {
        for (i in seq_len(nrow(df_participou))) {
          x_pos <- which(levels(df_plot$ano_fator) == as.character(df_participou$ano[i]))
          y_pos <- df_participou$jogos[i]
          
          p <- p + annotation_custom(
            grob = grob_bandeira,
            xmin = x_pos - largura_bandeira / 2,
            xmax = x_pos + largura_bandeira / 2,
            ymin = y_pos - altura_bandeira / 2,
            ymax = y_pos + altura_bandeira / 2
          )
        }
      } else {
        p <- p + geom_point(
          data = df_participou,
          size = 4,
          color = "#155885"
        )
      }
      
      p <- p + geom_text(
        data = df_participou[!is.na(df_participou$rotulo_pos), , drop = FALSE],
        aes(
          x = ano_fator,
          y = jogos + altura_bandeira * 0.72,
          label = rotulo_pos
        ),
        fontface = "bold",
        size = 3.5,
        color = "#1e293b",
        vjust = 0
      )
    }
    
    p +
      scale_y_continuous(
        breaks = seq(0, ceiling(max_y), by = 1),
        limits = c(0, limite_sup_y),
        expand = expansion(mult = c(0.02, 0.04))
      ) +
      labs(
        title = paste0("Jogos disputados por edição — ", nome_pt),
        subtitle = paste0("Seleção selecionada: ", nome_pt),
        x = "Edição da Copa do Mundo",
        y = "Quantidade de jogos disputados",
        caption = "Sem linha conectando edições; posição final exibida acima da bandeira."
      ) +
      theme_minimal(base_size = 12) +
      theme(
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1, face = "bold"),
        plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(face = "bold", color = "#0d6efd", size = 11),
        plot.margin = margin(10, 14, 10, 10)
      )
  })
  
  
  # Aba 2 - Público e Jogos
  
  fallback_traduzir_pais <- function(x) {
    if (exists("traduzir_pais_sede", mode = "function")) {
      return(traduzir_pais_sede(x))
    }
    if (exists("traduzir_selecao", mode = "function")) {
      return(traduzir_selecao(x))
    }
    x
  }
  
  # 1. Preparar opções do dropdown "Ano - País-Sede" + "Não selecionado"
  
  observe({
    req(nrow(wc_df) > 0)
    df_ord <- wc_df %>% arrange(desc(year))
    labels_pt <- paste0(df_ord$year, " - ", fallback_traduzir_pais(df_ord$host))
    opcoes_edicao <- c(
      "Não selecionado" = "NAO_SELECIONADO",
      setNames(as.character(df_ord$year), labels_pt)
    )
    
    sel_atual <- if (!is.null(input$edicao_sede) && input$edicao_sede %in% opcoes_edicao) {
      input$edicao_sede
    } else {
      "NAO_SELECIONADO"
    }
    
    updateSelectInput(session, "edicao_sede", choices = opcoes_edicao, selected = sel_atual)
  })
  
  # 2. Bandeiras da(s) sede(s) — trata 2002 (Korea/Japan) e modo "Não selecionado"
  
  output$bandeiras_sede_ui <- renderUI({
    req(input$edicao_sede)
    if (identical(input$edicao_sede, "NAO_SELECIONADO")) {
      return(
        tags$div(
          class = "mt-2 small text-muted",
          "Exibindo mapa-múndi histórico de países-sede."
        )
      )
    }
    
    ano_sel <- as.numeric(input$edicao_sede)
    host_str <- wc_df$host[wc_df$year == ano_sel][1]
    req(!is.na(host_str), host_str != "")
    
    iso_sedes <- switch(
      as.character(ano_sel),
      "1930" = c("uy" = "Uruguai"),
      "1934" = c("it" = "Itália"),
      "1938" = c("fr" = "França"),
      "1950" = c("br" = "Brasil"),
      "1954" = c("ch" = "Suíça"),
      "1958" = c("se" = "Suécia"),
      "1962" = c("cl" = "Chile"),
      "1966" = c("gb-eng" = "Inglaterra"),
      "1970" = c("mx" = "México"),
      "1974" = c("de" = "Alemanha"),
      "1978" = c("ar" = "Argentina"),
      "1982" = c("es" = "Espanha"),
      "1986" = c("mx" = "México"),
      "1990" = c("it" = "Itália"),
      "1994" = c("us" = "Estados Unidos"),
      "1998" = c("fr" = "França"),
      "2002" = c("kr" = "Coreia do Sul", "jp" = "Japão"),
      "2006" = c("de" = "Alemanha"),
      "2010" = c("za" = "África do Sul"),
      "2014" = c("br" = "Brasil"),
      "2018" = c("ru" = "Rússia"),
      setNames(character(0), character(0))
    )
    
    codigos_iso <- names(iso_sedes)
    nomes_pt <- unname(iso_sedes)
    
    elementos <- mapply(function(cod_iso, nome_pt) {
      tags$div(
        class = "d-flex align-items-center gap-2 mb-1",
        tags$img(
          src = paste0("https://flagcdn.com/w40/", cod_iso, ".png"),
          alt = nome_pt,
          height = "22px",
          style = "border-radius: 2px; border: 1px solid #dee2e6;"
        ),
        tags$span(class = "fw-semibold", nome_pt)
      )
    }, codigos_iso, nomes_pt, SIMPLIFY = FALSE)
    
    tags$div(
      class = "mt-2",
      elementos
    )
  })
  
  # 3. Partidas da edição selecionada + atualização da lista clicável de cidades
  
  partidas_edicao <- reactive({
    req(input$edicao_sede)
    if (identical(input$edicao_sede, "NAO_SELECIONADO")) {
      return(m_df[0, , drop = FALSE])
    }
    m_df %>%
      filter(year == as.numeric(input$edicao_sede)) %>%
      mutate(city = trimws(city))
  })
  
  observeEvent(partidas_edicao(), {
    if (identical(input$edicao_sede, "NAO_SELECIONADO")) {
      updateRadioButtons(
        session,
        "cidade_sede_filtro",
        choices = c("Todas as cidades" = "TODAS"),
        selected = "TODAS"
      )
      return()
    }
    
    cidades <- sort(unique(na.omit(partidas_edicao()$city)))
    updateRadioButtons(
      session,
      "cidade_sede_filtro",
      choices = c("Todas as cidades" = "TODAS", setNames(cidades, cidades)),
      selected = "TODAS"
    )
  })
  
  # 4. Indicadores da edição
  
  output$kpi_publico_edicao <- renderText({
    req(input$edicao_sede)
    if (identical(input$edicao_sede, "NAO_SELECIONADO")) return("—")
    pub <- wc_df$attendance[wc_df$year == as.numeric(input$edicao_sede)][1]
    if (is.na(pub)) return("—")
    format(pub, big.mark = ".", decimal.mark = ",")
  })
  
  output$kpi_total_jogos <- renderText({
    req(input$edicao_sede)
    if (identical(input$edicao_sede, "NAO_SELECIONADO")) return("—")
    row_ed <- wc_df[wc_df$year == as.numeric(input$edicao_sede), ][1, ]
    row_ed$games
  })
  
  output$kpi_total_selecoes <- renderText({
    req(input$edicao_sede)
    if (identical(input$edicao_sede, "NAO_SELECIONADO")) return("—")
    row_ed <- wc_df[wc_df$year == as.numeric(input$edicao_sede), ][1, ]
    row_ed$teams
  })
  
  output$kpi_num_sedes <- renderText({
    req(input$edicao_sede)
    if (identical(input$edicao_sede, "NAO_SELECIONADO")) return("—")
    n_distinct(partidas_edicao()$city, na.rm = TRUE)
  })
  
  # 5. KPI 2 (card azul): Nome da sede e número de jogos realizados na sede
  
  output$titulo_kpi_cidade <- renderText({
    req(input$edicao_sede, input$cidade_sede_filtro)
    if (identical(input$edicao_sede, "NAO_SELECIONADO")) return("Mapa-Múndi")
    if (input$cidade_sede_filtro == "TODAS") "Todas as Sedes" else input$cidade_sede_filtro
  })
  
  output$kpi_publico_cidade <- renderText({
    req(input$edicao_sede, input$cidade_sede_filtro)
    if (identical(input$edicao_sede, "NAO_SELECIONADO")) {
      return(length(unique(wc_df$year)))
    }
    df_ed <- partidas_edicao()
    if (input$cidade_sede_filtro == "TODAS") {
      nrow(df_ed)
    } else {
      sum(df_ed$city == input$cidade_sede_filtro, na.rm = TRUE)
    }
  })
  
  output$sub_kpi_cidade <- renderText({
    req(input$edicao_sede, input$cidade_sede_filtro)
    if (identical(input$edicao_sede, "NAO_SELECIONADO")) return("edições na base")
    if (input$cidade_sede_filtro == "TODAS") "total de jogos na edição" else "jogos na sede"
  })
  
  # Helper: Ícone vetorial de pin (estilo mapa) com furo interno
  
  grob_pin_localizacao <- function(x_npc, y_npc, largura_npc = 0.032, altura_npc = 0.052,
                                   cor_pin = "#1e88e5", cor_borda = "#0d47a1", cor_furo = "#ffffff") {
    ang <- seq(0, 2 * pi, length.out = 60)
    cy <- y_npc + altura_npc * 0.22
    rx <- largura_npc * 0.48
    ry <- altura_npc * 0.28
    
    superior_x <- x_npc + rx * cos(ang[ang >= -0.15 & ang <= pi + 0.15])
    superior_y <- cy + ry * sin(ang[ang >= -0.15 & ang <= pi + 0.15])
    ponta_y <- y_npc - altura_npc * 0.48
    
    px <- c(superior_x, x_npc)
    py <- c(superior_y, ponta_y)
    
    furo_x <- x_npc + (rx * 0.42) * cos(ang)
    furo_y <- cy + (ry * 0.42) * sin(ang)
    
    grid::grobTree(
      grid::polygonGrob(
        x = grid::unit(px, "npc"),
        y = grid::unit(py, "npc"),
        gp = grid::gpar(fill = cor_pin, col = cor_borda, lwd = 1.3)
      ),
      grid::polygonGrob(
        x = grid::unit(furo_x, "npc"),
        y = grid::unit(furo_y, "npc"),
        gp = grid::gpar(fill = cor_furo, col = cor_borda, lwd = 1.0)
      )
    )
  }
  
  coords_para_npc <- function(x, y, xlim_v, ylim_v) {
    list(
      x = (x - xlim_v[1]) / (xlim_v[2] - xlim_v[1]),
      y = (y - ylim_v[1]) / (ylim_v[2] - ylim_v[1])
    )
  }
  
  # 6.Configuração dos mapas das sedes 
  
  output$mapa_sedes <- renderPlot({
    req(input$edicao_sede)
    cor_agua <- "#b8dff8"
    cor_vizinho <- "#cfd6de"
    cor_borda <- "#64748b"
    cor_sede_dourado <- ggplot2::alpha("#eab308", 0.50)
    
    mapa_mundo <- map_data("world")
    
    mapear_regioes_host <- function(host_val) {
      h <- trimws(as.character(host_val))
      if (grepl("Korea", h, ignore.case = TRUE) && grepl("Japan", h, ignore.case = TRUE)) {
        return(c("South Korea", "Japan"))
      }
      switch(
        h,
        "USA" = "USA",
        "United States" = "USA",
        "England" = "UK",
        "UK" = "UK",
        "United Kingdom" = "UK",
        "Korea South" = "South Korea",
        "South Korea" = "South Korea",
        "Germany FR" = "Germany",
        "West Germany" = "Germany",
        "Germany" = "Germany",
        "Russia" = "Russia",
        "Soviet Union" = "Russia",
        "Brazil" = "Brazil",
        "Argentina" = "Argentina",
        "Uruguay" = "Uruguay",
        "Chile" = "Chile",
        "Mexico" = "Mexico",
        "Italy" = "Italy",
        "France" = "France",
        "Switzerland" = "Switzerland",
        "Sweden" = "Sweden",
        "Spain" = "Spain",
        "South Africa" = "South Africa",
        "Japan" = "Japan",
        h
      )
    }
    
    # --- MODO 1: "Não selecionado" -> Mapa-múndi com países-sede destacados e anos ---
    
    if (identical(input$edicao_sede, "NAO_SELECIONADO")) {
      df_validos <- wc_df[!is.na(wc_df$host) & nzchar(trimws(as.character(wc_df$host))), , drop = FALSE]
      
      linhas_sede <- list()
      idx_l <- 1L
      for (i in seq_len(nrow(df_validos))) {
        ano_i <- as.integer(df_validos$year[i])
        regs_i <- mapear_regioes_host(df_validos$host[i])
        for (r in regs_i) {
          r_limpo <- trimws(as.character(r))
          if (nzchar(r_limpo)) {
            linhas_sede[[idx_l]] <- data.frame(
              year = ano_i,
              regiao_mapa = r_limpo,
              stringsAsFactors = FALSE
            )
            idx_l <- idx_l + 1L
          }
        }
      }
      
      # Detecta altura real do plotOutput (maior quando expandido em full_screen)
      alt_px <- session$clientData[["output_mapa_sedes_height"]]
      if (is.null(alt_px) || !is.numeric(alt_px) || alt_px <= 0) {
        alt_px <- 460
      }
      
      # Fator de escala: ~1.0 em 460px e sobe no modo expandido (ex.: ~1.6-1.8 em tela cheia)
      fator_exp <- max(1.0, min(2.0, alt_px / 460))
      tam_rotulo <- 3.1 * fator_exp
      tam_titulo <- 13 * fator_exp
      tam_ponto  <- 2.3 * fator_exp
      
      xlim_w <- c(-162, 172)
      ylim_w <- c(-54, 76)
      
      if (length(linhas_sede) == 0L) {
        return(
          ggplot() +
            geom_polygon(
              data = mapa_mundo,
              aes(x = long, y = lat, group = group),
              fill = cor_vizinho,
              color = cor_borda,
              linewidth = 0.25
            ) +
            coord_cartesian(xlim = xlim_w, ylim = ylim_w, expand = FALSE) +
            theme_void() +
            theme(
              panel.background = element_rect(fill = cor_agua, color = NA),
              plot.background = element_rect(fill = cor_agua, color = NA),
              plot.margin = margin(0, 0, 0, 0)
            )
        )
      }
      
      df_sedes_hist <- do.call(rbind, linhas_sede)
      regioes_unicas <- sort(unique(df_sedes_hist$regiao_mapa))
      
      sedes_resumo <- do.call(rbind, lapply(regioes_unicas, function(reg) {
        anos_reg <- sort(unique(df_sedes_hist$year[df_sedes_hist$regiao_mapa == reg]))
        nome_pt <- switch(
          reg,
          "USA" = "Estados Unidos",
          "UK" = "Reino Unido",
          "South Korea" = "Coreia do Sul",
          "Russia" = "Rússia",
          fallback_traduzir_pais(reg)
        )
        data.frame(
          regiao_mapa = reg,
          nome_pt = nome_pt,
          anos = paste(anos_reg, collapse = ", "),
          rotulo_mapa = paste0(nome_pt, " (", paste(anos_reg, collapse = ", "), ")"),
          stringsAsFactors = FALSE
        )
      }))
      
      mapa_mundo_sede <- mapa_mundo[mapa_mundo$region %in% sedes_resumo$regiao_mapa, , drop = FALSE]
      
      offsets_rotulo <- list(
        "UK"           = c(dlon = -16, dlat =  10),
        "Sweden"       = c(dlon =   6, dlat =   9),
        "Germany"      = c(dlon =  16, dlat =  13),
        "Switzerland"  = c(dlon =  18, dlat =   2),
        "France"       = c(dlon = -18, dlat =  -2),
        "Italy"        = c(dlon =  16, dlat =  -9),
        "Spain"        = c(dlon = -18, dlat = -13),
        "Russia"       = c(dlon =   0, dlat =   4),
        "South Korea"  = c(dlon =  14, dlat =  -5),
        "Japan"        = c(dlon =  16, dlat =   6),
        "USA"          = c(dlon =  -4, dlat =   2),
        "Mexico"       = c(dlon = -10, dlat =  -6),
        "Brazil"       = c(dlon =  -4, dlat =   0),
        "Uruguay"      = c(dlon =  12, dlat =  -6),
        "Argentina"    = c(dlon = -12, dlat = -11),
        "Chile"        = c(dlon = -16, dlat =  -4),
        "South Africa" = c(dlon =   0, dlat =  -9)
      )
      
      centroides_sedes <- do.call(rbind, lapply(seq_len(nrow(sedes_resumo)), function(k) {
        reg_k <- sedes_resumo$regiao_mapa[k]
        sub_m <- mapa_mundo_sede[mapa_mundo_sede$region == reg_k, , drop = FALSE]
        if (nrow(sub_m) == 0L) return(NULL)
        lon_c <- mean(range(sub_m$long, na.rm = TRUE))
        lat_c <- mean(range(sub_m$lat, na.rm = TRUE))
        
        off <- offsets_rotulo[[reg_k]]
        if (is.null(off)) off <- c(dlon = 0, dlat = 0)
        
        data.frame(
          region = reg_k,
          long = lon_c,
          lat = lat_c,
          long_lbl = lon_c + off[["dlon"]],
          lat_lbl = lat_c + off[["dlat"]],
          rotulo_mapa = sedes_resumo$rotulo_mapa[k],
          stringsAsFactors = FALSE
        )
      }))
      
      g <- ggplot() +
        geom_polygon(
          data = mapa_mundo,
          aes(x = long, y = lat, group = group),
          fill = cor_vizinho,
          color = cor_borda,
          linewidth = 0.25
        )
      
      if (nrow(mapa_mundo_sede) > 0L) {
        g <- g + geom_polygon(
          data = mapa_mundo_sede,
          aes(x = long, y = lat, group = group),
          fill = cor_sede_dourado,
          color = "#9a6b00",
          linewidth = 0.45
        )
      }
      
      if (!is.null(centroides_sedes) && nrow(centroides_sedes) > 0L) {
        g <- g +
          geom_segment(
            data = centroides_sedes,
            aes(x = long, y = lat, xend = long_lbl, yend = lat_lbl),
            color = "#475569",
            linewidth = 0.4 * fator_exp
          ) +
          geom_point(
            data = centroides_sedes,
            aes(x = long, y = lat),
            color = "#b45309",
            size = tam_ponto
          ) +
          geom_label(
            data = centroides_sedes,
            aes(x = long_lbl, y = lat_lbl, label = rotulo_mapa),
            size = tam_rotulo,
            fontface = "bold",
            fill = "#ffffff",
            color = "#1e293b",
            label.padding = ggplot2::unit(0.14 * fator_exp, "lines"),
            alpha = 0.94
          )
      }
      
      return(
        g +
          coord_cartesian(xlim = xlim_w, ylim = ylim_w, expand = FALSE) +
          labs(
            title = "Países que já sediaram edições da Copa do Mundo e respectivos anos",
            x = NULL,
            y = NULL
          ) +
          theme_minimal(base_size = 11 * fator_exp) +
          theme(
            panel.background = element_rect(fill = cor_agua, color = NA),
            plot.background = element_rect(fill = cor_agua, color = NA),
            panel.grid = element_blank(),
            axis.text = element_blank(),
            axis.ticks = element_blank(),
            plot.title = element_text(
              face = "bold",
              size = tam_titulo,
              hjust = 0.5,
              margin = margin(t = 8 * fator_exp, b = 6 * fator_exp)
            ),
            plot.margin = margin(0, 0, 0, 0)
          )
      )
    }
    
    # --- MODO 2: Edição selecionada (países-sede em dourado alpha 0.50 + vizinhos em cinza) ---
    
    ano_sel <- as.numeric(input$edicao_sede)
    df_ed <- partidas_edicao()
    host_atual <- wc_df$host[wc_df$year == ano_sel][1]
    regioes_sede_ed <- mapear_regioes_host(host_atual)
    
    mapa_nomes_cidades <- c(
      "Ekaterinburg" = "Yekaterinburg",
      "Nizhny Novgorod" = "Nizhniy Novgorod",
      "Rostov-on-Don" = "Rostov-na-Donu",
      "Saint Petersburg" = "Saint Petersburg",
      "St. Petersburg" = "Saint Petersburg",
      "Rio De Janeiro" = "Rio de Janeiro",
      "Sao Paulo" = "Sao Paulo",
      "Brasilia" = "Brasilia",
      "Cuiaba" = "Cuiaba",
      "Foxborough" = "Boston",
      "East Rutherford" = "New York",
      "Pasadena" = "Los Angeles",
      "Pontiac" = "Detroit",
      "Saint-Denis" = "Paris",
      "Gelsenkirchen" = "Gelsenkirchen",
      "Kaiserslautern" = "Kaiserslautern"
    )
    
    # Coordenadas dos estádios nas sedes revisadas, com prioridade sobre o centro urbano.
    # Beira-Rio (A DEZ), Stanford Stadium (Olympedia), Royal Bafokeng e Arena Pernambuco.
    coords_estadios_auditados <- data.frame(
      city = c("Porto Alegre", "Stanford", "Phokeng", "São Lourenço da Mata"),
      long_estadio = c(-51.2361, -122.161111, 27.1607, -35.00833),
      lat_estadio = c(-30.0655, 37.434444, -25.5786, -8.04056),
      stringsAsFactors = FALSE
    )
    
    coords_fallback <- data.frame(
      city = c(
        "Moscow", "Saint Petersburg", "Kazan", "Sochi",
        "Nizhny Novgorod", "Volgograd", "Samara", "Rostov-on-Don",
        "Kaliningrad", "Saransk", "Ekaterinburg"
      ),
      long_fb = c(
        37.6173, 30.3351, 49.1064, 39.7303,
        44.0059, 44.5089, 50.1002, 39.7233,
        20.4522, 45.1749, 60.6057
      ),
      lat_fb = c(
        55.7558, 59.9343, 55.7887, 43.5855,
        56.2965, 48.7080, 53.1959, 47.2357,
        54.7104, 54.1838, 56.8389
      ),
      stringsAsFactors = FALSE
    )
    
    data("world.cities", package = "maps", envir = environment())
    paises_wc <- unique(c(regioes_sede_ed, "Korea South", "England", "Scotland", "Wales"))
    
    cidades_ed <- df_ed %>%
      count(city, name = "jogos") %>%
      mutate(
        city_lookup = ifelse(city %in% names(mapa_nomes_cidades), mapa_nomes_cidades[city], city)
      ) %>%
      left_join(
        world.cities %>%
          filter(country.etc %in% paises_wc) %>%
          group_by(name) %>%
          slice_max(pop, n = 1, with_ties = FALSE) %>%
          ungroup() %>%
          select(name, long_wc = long, lat_wc = lat),
        by = c("city_lookup" = "name")
      ) %>%
      left_join(coords_fallback, by = "city") %>%
      left_join(coords_estadios_auditados, by = "city") %>%
      mutate(
        long = coalesce(long_estadio, long_wc, long_fb),
        lat = coalesce(lat_estadio, lat_wc, lat_fb)
      ) %>%
      filter(!is.na(lat), !is.na(long)) %>%
      mutate(
        destaque = ifelse(
          input$cidade_sede_filtro != "TODAS" & city == input$cidade_sede_filtro,
          "Selecionada", "Demais sedes"
        )
      )
    
    if (ano_sel == 2018) {
      xlim_val <- c(18.0, 64.0)
      ylim_val <- c(41.5, 62.5)
    } else if (ano_sel == 2002) {
      xlim_val <- c(124.0, 146.5)
      ylim_val <- c(31.0, 46.0)
    } else if (ano_sel == 1994) {
      xlim_val <- c(-126, -66)
      ylim_val <- c(24, 50)
    } else if (ano_sel == 1998 || ano_sel == 1938) {
      xlim_val <- c(-5.5, 9.8)
      ylim_val <- c(41.3, 51.3)
    } else if (ano_sel == 1982) {
      xlim_val <- c(-9.5, 4.5)
      ylim_val <- c(35.8, 44.0)
    } else {
      mapa_sede_temp <- mapa_mundo %>% filter(region %in% regioes_sede_ed)
      x_rng <- range(mapa_sede_temp$long, na.rm = TRUE)
      y_rng <- range(mapa_sede_temp$lat, na.rm = TRUE)
      dx <- max(diff(x_rng) * 0.15, 2.0)
      dy <- max(diff(y_rng) * 0.15, 2.0)
      xlim_val <- c(x_rng[1] - dx, x_rng[2] + dx)
      ylim_val <- c(y_rng[1] - dy, y_rng[2] + dy)
    }
    
    mapa_vizinhos <- mapa_mundo %>%
      filter(
        long >= xlim_val[1] - 5, long <= xlim_val[2] + 5,
        lat >= ylim_val[1] - 5, lat <= ylim_val[2] + 5,
        !(region %in% regioes_sede_ed)
      )
    
    mapa_sedes_pol <- mapa_mundo %>%
      filter(region %in% regioes_sede_ed)
    
    lat_ref <- mean(ylim_val)
    ratio_ed <- 1 / cos(lat_ref * pi / 180)
    
    p <- ggplot() +
      geom_polygon(
        data = mapa_vizinhos,
        aes(x = long, y = lat, group = group),
        fill = cor_vizinho,
        color = cor_borda,
        linewidth = 0.35
      ) +
      geom_polygon(
        data = mapa_sedes_pol,
        aes(x = long, y = lat, group = group),
        fill = cor_sede_dourado,
        color = "#9a6b00",
        linewidth = 0.55
      )
    
    if (nrow(cidades_ed) > 0) {
      for (i in seq_len(nrow(cidades_ed))) {
        eh_sel <- identical(cidades_ed$destaque[i], "Selecionada")
        npc <- coords_para_npc(cidades_ed$long[i], cidades_ed$lat[i], xlim_val, ylim_val)
        escala <- if (eh_sel) 1.35 else 1.0
        cor_p <- if (eh_sel) "#e53935" else "#2196f3"
        cor_b <- if (eh_sel) "#8e0000" else "#0d47a1"
        
        p <- p + annotation_custom(
          grob = grob_pin_localizacao(
            x_npc = npc$x,
            y_npc = npc$y,
            largura_npc = 0.032 * escala,
            altura_npc = 0.052 * escala,
            cor_pin = cor_p,
            cor_borda = cor_b,
            cor_furo = "#ffffff"
          ),
          xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf
        )
      }
      
      p <- p + geom_text_repel(
        data = cidades_ed,
        aes(
          x = long, y = lat, label = city,
          color = destaque,
          fontface = ifelse(destaque == "Selecionada", "bold", "plain")
        ),
        size = 3.6,
        box.padding = 0.4,
        point.padding = 0.3,
        segment.color = "#495057",
        segment.size = 0.35,
        max.overlaps = Inf
      ) +
        scale_color_manual(values = c("Selecionada" = "#c1121f", "Demais sedes" = "#0b3c5d"))
    }
    
    p +
      coord_fixed(ratio = ratio_ed, xlim = xlim_val, ylim = ylim_val) +
      theme_void() +
      theme(
        legend.position = "none",
        panel.background = element_rect(fill = cor_agua, color = NA)
      )
  })
  
  # 7. Tabela de jogos: seleções em português, sem coluna de público e células centralizadas
  
  output$tabela_jogos_sede <- renderTable({
    req(input$edicao_sede, input$cidade_sede_filtro)
    if (identical(input$edicao_sede, "NAO_SELECIONADO")) {
      return(
        data.frame(
          Aviso = "Selecione uma edição da Copa no filtro lateral para visualizar as partidas.",
          check.names = FALSE
        )
      )
    }
    
    df_tab <- partidas_edicao()
    
    if (input$cidade_sede_filtro != "TODAS") {
      df_tab <- df_tab %>% filter(city == input$cidade_sede_filtro)
    }
    if ("date" %in% names(df_tab)) {
      df_tab <- df_tab %>% arrange(date)
    }
    
    tem_win_cond <- "win_conditions" %in% names(df_tab)
    fase_pt <- traduzir_fase(df_tab$stage)
    home_pt <- traduzir_selecao(df_tab$home_team)
    away_pt <- traduzir_selecao(df_tab$away_team)
    cond_pt <- if (tem_win_cond) traduzir_condicao_vitoria(df_tab$win_conditions) else rep("", nrow(df_tab))
    
    placar_col <- ifelse(
      !is.na(cond_pt) & cond_pt != "",
      paste0(df_tab$home_score, " - ", df_tab$away_score, " (", cond_pt, ")"),
      paste0(df_tab$home_score, " - ", df_tab$away_score)
    )
    
    data.frame(
      Fase = fase_pt,
      Partida = paste(home_pt, "x", away_pt),
      Placar = placar_col,
      Sede = df_tab$city,
      check.names = FALSE
    )
  }, striped = TRUE, hover = TRUE, spacing = "xs", align = "c", width = "100%")
  
  
  # Aba 3 - Desempenho das seleções por copa
  
  # --- Funções auxiliares para a aba Gols em Copas ---
  if (!exists("traduzir_selecao_gols")) {
    traduzir_selecao_gols <- function(x) {
      if (exists("traduzir_selecao", mode = "function")) {
        return(traduzir_selecao(x))
      }
      mapa <- c(
        "Argentina" = "Argentina",
        "Australia" = "Austrália",
        "Austria" = "Áustria",
        "Belgium" = "Bélgica",
        "Bolivia" = "Bolívia",
        "Brazil" = "Brasil",
        "Bulgaria" = "Bulgária",
        "Cameroon" = "Camarões",
        "Canada" = "Canadá",
        "Chile" = "Chile",
        "China PR" = "China",
        "Colombia" = "Colômbia",
        "Costa Rica" = "Costa Rica",
        "Croatia" = "Croácia",
        "Cuba" = "Cuba",
        "Czechoslovakia" = "Tchecoslováquia",
        "Denmark" = "Dinamarca",
        "Ecuador" = "Equador",
        "Egypt" = "Egito",
        "England" = "Inglaterra",
        "France" = "França",
        "Germany" = "Alemanha",
        "Germany FR" = "Alemanha Ocidental",
        "Ghana" = "Gana",
        "Greece" = "Grécia",
        "Hungary" = "Hungria",
        "Iran" = "Irã",
        "Iraq" = "Iraque",
        "Ireland" = "Irlanda",
        "Republic of Ireland" = "Irlanda",
        "Northern Ireland" = "Irlanda do Norte",
        "Israel" = "Israel",
        "Italy" = "Itália",
        "Ivory Coast" = "Costa do Marfim",
        "Côte d'Ivoire" = "Costa do Marfim",
        "Jamaica" = "Jamaica",
        "Japan" = "Japão",
        "Mexico" = "México",
        "Morocco" = "Marrocos",
        "Netherlands" = "Holanda",
        "New Zealand" = "Nova Zelândia",
        "Nigeria" = "Nigéria",
        "North Korea" = "Coreia do Norte",
        "Norway" = "Noruega",
        "Panama" = "Panamá",
        "Paraguay" = "Paraguai",
        "Peru" = "Peru",
        "Poland" = "Polônia",
        "Portugal" = "Portugal",
        "Romania" = "Romênia",
        "Russia" = "Rússia",
        "Saudi Arabia" = "Arábia Saudita",
        "Scotland" = "Escócia",
        "Senegal" = "Senegal",
        "Serbia" = "Sérvia",
        "Serbia and Montenegro" = "Sérvia e Montenegro",
        "Slovakia" = "Eslováquia",
        "Slovenia" = "Eslovênia",
        "South Africa" = "África do Sul",
        "South Korea" = "Coreia do Sul",
        "Soviet Union" = "União Soviética",
        "Spain" = "Espanha",
        "Sweden" = "Suécia",
        "Switzerland" = "Suíça",
        "Togo" = "Togo",
        "Trinidad and Tobago" = "Trinidad e Tobago",
        "Tunisia" = "Tunísia",
        "Turkey" = "Turquia",
        "Ukraine" = "Ucrânia",
        "United Arab Emirates" = "Emirados Árabes Unidos",
        "United States" = "Estados Unidos",
        "USA" = "Estados Unidos",
        "Uruguay" = "Uruguai",
        "Wales" = "País de Gales",
        "Yugoslavia" = "Iugoslávia",
        "Zaire" = "Zaire"
      )
      res <- unname(mapa[x])
      ifelse(is.na(res) | res == "", x, res)
    }
  }
  
  traduzir_sede_gols <- function(host_str, ano = NULL) {
    mapa_sedes <- c(
      "Uruguay" = "Uruguai",
      "Italy" = "Itália",
      "France" = "França",
      "Brazil" = "Brasil",
      "Switzerland" = "Suíça",
      "Sweden" = "Suécia",
      "Chile" = "Chile",
      "England" = "Inglaterra",
      "Mexico" = "México",
      "Germany" = "Alemanha",
      "Germany FR" = "Alemanha Ocidental",
      "Argentina" = "Argentina",
      "Spain" = "Espanha",
      "USA" = "Estados Unidos",
      "United States" = "Estados Unidos",
      "South Korea" = "Coreia do Sul",
      "Korea, South" = "Coreia do Sul",
      "Japan" = "Japão",
      "South Africa" = "África do Sul",
      "Russia" = "Rússia",
      "Qatar" = "Catar"
    )
    vapply(seq_along(host_str), function(i) {
      item <- host_str[i]
      ano_i <- if (!is.null(ano)) ano[i] else NA
      if (!is.na(ano_i) && as.numeric(ano_i) == 2002) {
        return("Coreia do Sul - Japão")
      }
      if (is.na(item) || trimws(item) == "") return("")
      partes <- trimws(unlist(strsplit(item, ",|/|-")))
      partes <- partes[partes != ""]
      partes_pt <- ifelse(partes %in% names(mapa_sedes), unname(mapa_sedes[partes]), traduzir_selecao_gols(partes))
      paste(partes_pt, collapse = " - ")
    }, character(1))
  }
  
  # 1. Popular lista suspensa "Ano - País-Sede"
  
  observe({
    req(nrow(wc_df) > 0)
    df_ord <- wc_df %>% dplyr::arrange(dplyr::desc(year))
    labels_gols <- paste(df_ord$year, "-", traduzir_sede_gols(df_ord$host, df_ord$year))
    opcoes <- setNames(as.character(df_ord$year), labels_gols)
    
    sel <- if (!is.null(input$edicao_gols) && input$edicao_gols %in% opcoes) {
      input$edicao_gols
    } else {
      opcoes[1]
    }
    
    updateSelectInput(
      session,
      inputId = "edicao_gols",
      choices = opcoes,
      selected = sel
    )
  })
  
  # 2. Bandeiras da(s) sede(s) por edição selecionada (1930-2022)
  
  output$bandeiras_gols_ui <- renderUI({
    req(input$edicao_gols)
    ano_sel <- as.numeric(input$edicao_gols)
    
    sedes_info <- switch(
      as.character(ano_sel),
      "1930" = c("uy" = "Uruguai"),
      "1934" = c("it" = "Itália"),
      "1938" = c("fr" = "França"),
      "1950" = c("br" = "Brasil"),
      "1954" = c("ch" = "Suíça"),
      "1958" = c("se" = "Suécia"),
      "1962" = c("cl" = "Chile"),
      "1966" = c("gb-eng" = "Inglaterra"),
      "1970" = c("mx" = "México"),
      "1974" = c("de" = "Alemanha"),
      "1978" = c("ar" = "Argentina"),
      "1982" = c("es" = "Espanha"),
      "1986" = c("mx" = "México"),
      "1990" = c("it" = "Itália"),
      "1994" = c("us" = "Estados Unidos"),
      "1998" = c("fr" = "França"),
      "2002" = c("kr" = "Coreia do Sul", "jp" = "Japão"),
      "2006" = c("de" = "Alemanha"),
      "2010" = c("za" = "África do Sul"),
      "2014" = c("br" = "Brasil"),
      "2018" = c("ru" = "Rússia"),
      "2022" = c("qa" = "Catar"),
      setNames(character(0), character(0))
    )
    
    codigos <- names(sedes_info)
    nomes_pt <- unname(sedes_info)
    
    elementos <- mapply(function(cod, nome) {
      tags$div(
        class = "d-flex align-items-center gap-2 mb-1",
        tags$img(
          src = paste0("https://flagcdn.com/w40/", cod, ".png"),
          alt = nome,
          height = "22px",
          style = "border-radius: 2px; border: 1px solid #dee2e6;"
        ),
        tags$span(class = "fw-semibold", nome)
      )
    }, codigos, nomes_pt, SIMPLIFY = FALSE)
    
    tags$div(class = "mt-2", elementos)
  })
  
  # Evolução histórica em todas as edições.
  gols_historicos <- m_df %>%
    transmute(year = as.integer(year), gols = home_score + away_score)
  resumo_historico_gols <- gols_historicos %>%
    group_by(year) %>%
    summarise(
      jogos = n(),
      total = sum(gols),
      media = mean(gols),
      mediana = median(gols),
      inferior = quantile(gols, 0.25, names = FALSE),
      superior = quantile(gols, 0.75, names = FALSE),
      .groups = "drop"
    )
  
  ano_consultado <- reactive({
    anos <- resumo_historico_gols$year
    ano <- input$edicao_media_gols
    if (length(ano) == 1L && ano %in% anos) as.integer(ano) else min(anos)
  })
  
  output$resumo_media_gols <- renderText({
    r <- resumo_historico_gols[resumo_historico_gols$year == ano_consultado(), ]
    decimal <- function(x) format(x, trim = TRUE, decimal.mark = ",")
    paste0(
      r$year, " · ", r$jogos, " jogos · ", r$total, " gols · Média: ",
      formatC(r$media, format = "f", digits = 2, decimal.mark = ","),
      " · Mediana: ", decimal(r$mediana),
      " · Faixa central: ", decimal(r$inferior), " a ", decimal(r$superior), " gols"
    )
  })
  
  output$grafico_media_gols <- renderPlot({
    anos <- resumo_historico_gols$year
    ano <- ano_consultado()
    individual <- identical(input$modo_media_gols, "individual")
    selecionada <- resumo_historico_gols[anos == ano, ]
    edicoes_visiveis <- if (individual) ano else anos[anos <= ano]
    partidas_visiveis <- gols_historicos[gols_historicos$year %in% edicoes_visiveis, ]
    medias_visiveis <- resumo_historico_gols[anos %in% edicoes_visiveis, ]
    maior_placar <- max(gols_historicos$gols)
    cor_media <- "#087D71"
    cor_caixa <- "#507591"
    
    # Os limites verticais são os mesmos para qualquer edição ou modo.
    grafico <- ggplot(partidas_visiveis, aes(x = year, y = gols, group = year))
    if (!individual) {
      grafico <- grafico +
        geom_vline(xintercept = ano, colour = "#ACB8C2", linewidth = 0.55, linetype = "dashed")
    }
    grafico <- grafico +
      geom_boxplot(
        width = if (individual) 0.26 else 2.4,
        colour = cor_caixa, fill = "#DBE7EF", linewidth = 0.55,
        outlier.colour = "#556572", outlier.size = 1.55, outlier.alpha = 0.8
      )
    if (nrow(medias_visiveis) > 1L) {
      grafico <- grafico +
        geom_line(data = medias_visiveis, aes(y = media, group = 1),
                  colour = cor_media, linewidth = 1)
    }
    grafico +
      geom_point(data = selecionada, aes(y = media), size = if (individual) 4.6 else 3.9,
                 shape = 21, colour = "#FFFFFF", fill = cor_media, stroke = 0.9) +
      scale_x_continuous(
        breaks = if (individual) ano else c(1930, 1954, 1974, 1994, 2018),
        limits = if (individual) ano + c(-0.5, 0.5) else range(anos) + c(-2.5, 2.5),
        expand = expansion(mult = 0)
      ) +
      scale_y_continuous(breaks = seq(0, maior_placar, by = 2),
                         limits = c(0, maior_placar),
                         expand = expansion(add = c(0.35, 0.6))) +
      labs(x = "Edição da Copa", y = "Gols por jogo") +
      theme_minimal(base_size = 13) +
      theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank())
  }, alt = "Distribuição e média de gols por jogo. Use o controle abaixo para avançar pelas edições ou consultar uma única Copa.")
  
  # 3. Partidas da edição selecionada
  
  jogos_edicao_gols <- reactive({
    req(input$edicao_gols)
    m_df %>%
      dplyr::filter(year == as.numeric(input$edicao_gols))
  })
  
  # 4. Tabela consolidada de posições, gols e resultados por seleção na edição
  
  classificacao_edicao_gols <- reactive({
    req(input$edicao_gols)
    ano_sel <- as.numeric(input$edicao_gols)
    df_j <- jogos_edicao_gols()
    req(nrow(df_j) > 0)
    
    mandantes <- df_j %>%
      dplyr::transmute(
        selecao_raw = home_team,
        gols_pro = as.numeric(home_score),
        gols_contra = as.numeric(away_score)
      )
    
    visitantes <- df_j %>%
      dplyr::transmute(
        selecao_raw = away_team,
        gols_pro = as.numeric(away_score),
        gols_contra = as.numeric(home_score)
      )
    
    resumo <- dplyr::bind_rows(mandantes, visitantes) %>%
      dplyr::filter(!is.na(selecao_raw), trimws(selecao_raw) != "") %>%
      dplyr::group_by(selecao_raw) %>%
      dplyr::summarise(
        jogos = dplyr::n(),
        gols_marcados = sum(gols_pro, na.rm = TRUE),
        gols_sofridos = sum(gols_contra, na.rm = TRUE),
        saldo_gols = gols_marcados - gols_sofridos,
        vitorias = sum(gols_pro > gols_contra, na.rm = TRUE),
        empates = sum(gols_pro == gols_contra, na.rm = TRUE),
        derrotas = sum(gols_pro < gols_contra, na.rm = TRUE),
        pontos = vitorias * 3 + empates,
        .groups = "drop"
      )
    
    linha_wc <- wc_df[wc_df$year == ano_sel, , drop = FALSE]
    podio_rank <- rep(NA_integer_, nrow(resumo))
    
    if (nrow(linha_wc) > 0) {
      if ("winner" %in% names(linha_wc) && !is.na(linha_wc$winner[1])) {
        podio_rank[resumo$selecao_raw == linha_wc$winner[1]] <- 1L
      }
      if ("second" %in% names(linha_wc) && !is.na(linha_wc$second[1])) {
        podio_rank[resumo$selecao_raw == linha_wc$second[1]] <- 2L
      }
      if ("third" %in% names(linha_wc) && !is.na(linha_wc$third[1])) {
        podio_rank[resumo$selecao_raw == linha_wc$third[1]] <- 3L
      }
      if ("fourth" %in% names(linha_wc) && !is.na(linha_wc$fourth[1])) {
        podio_rank[resumo$selecao_raw == linha_wc$fourth[1]] <- 4L
      }
    }
    
    resumo %>%
      dplyr::mutate(
        podio_rank = podio_rank,
        selecao_pt = traduzir_selecao_gols(selecao_raw)
      ) %>%
      dplyr::arrange(
        dplyr::desc(!is.na(podio_rank)),
        dplyr::coalesce(podio_rank, 999L),
        dplyr::desc(pontos),
        dplyr::desc(saldo_gols),
        dplyr::desc(gols_marcados),
        selecao_pt
      ) %>%
      dplyr::mutate(
        posicao = dplyr::row_number(),
        posicao_rotulo = paste0(posicao, "º")
      )
  })
  
  # 5. Atualizar lista clicável de seleções participantes da edição
  
  observeEvent(classificacao_edicao_gols(), {
    df_c <- classificacao_edicao_gols()
    req(nrow(df_c) > 0)
    
    opcoes_sel <- setNames(df_c$selecao_raw, df_c$selecao_pt)
    sel_atual <- if (!is.null(input$selecao_gols_filtro) && input$selecao_gols_filtro %in% opcoes_sel) {
      input$selecao_gols_filtro
    } else {
      opcoes_sel[1]
    }
    
    updateRadioButtons(
      session,
      inputId = "selecao_gols_filtro",
      choices = opcoes_sel,
      selected = sel_atual
    )
  })
  
  # 6. Cards fixos da edição: Total de Gols da Copa e Média de Gols por Jogo
  
  output$kpi_total_gols_copa <- renderText({
    req(input$edicao_gols)
    ano_sel <- as.numeric(input$edicao_gols)
    total_gols <- wc_df$goals_scored[wc_df$year == ano_sel][1]
    req(!is.na(total_gols))
    format(total_gols, big.mark = ".", decimal.mark = ",")
  })
  
  output$kpi_media_gols_jogo <- renderText({
    req(input$edicao_gols)
    ano_sel <- as.numeric(input$edicao_gols)
    linha_ed <- wc_df[wc_df$year == ano_sel, , drop = FALSE][1, , drop = FALSE]
    req(nrow(linha_ed) > 0, !is.na(linha_ed$goals_scored), !is.na(linha_ed$games), linha_ed$games > 0)
    media_jogo <- linha_ed$goals_scored / linha_ed$games
    format(round(media_jogo, 2), nsmall = 2, decimal.mark = ",")
  })
  
  # 7. Cards filtrados pela seleção clicada na edição
  
  selecao_stats_gols <- reactive({
    req(input$selecao_gols_filtro)
    df_c <- classificacao_edicao_gols()
    linha <- df_c %>% dplyr::filter(selecao_raw == input$selecao_gols_filtro)
    req(nrow(linha) > 0)
    linha[1, , drop = FALSE]
  })
  
  output$kpi_gols_marcados <- renderText({
    format(selecao_stats_gols()$gols_marcados, big.mark = ".", decimal.mark = ",")
  })
  
  output$kpi_gols_sofridos <- renderText({
    format(selecao_stats_gols()$gols_sofridos, big.mark = ".", decimal.mark = ",")
  })
  
  output$kpi_saldo_gols <- renderText({
    saldo <- selecao_stats_gols()$saldo_gols
    sinal <- if (saldo > 0) "+" else ""
    paste0(sinal, format(saldo, big.mark = ".", decimal.mark = ","))
  })
  
  output$kpi_posicao_final <- renderText({
    selecao_stats_gols()$posicao_rotulo
  })
  
  # Gols por partida da seleção na edição escolhida.
  output$grafico_gols_partidas <- renderPlot({
    selecao <- input$selecao_gols_filtro
    req(selecao)
    
    partidas <- jogos_edicao_gols() %>%
      filter(home_team == selecao | away_team == selecao) %>%
      arrange(date)
    validate(need(nrow(partidas) > 0, "Selecione uma equipe que disputou esta edição."))
    
    lado_casa <- partidas$home_team == selecao
    adversario <- traduzir_selecao_gols(ifelse(lado_casa, partidas$away_team, partidas$home_team))
    data_curta <- format(as.Date(partidas$date), "%d/%m")
    rotulos <- vapply(paste0(adversario, " · ", data_curta), function(rotulo) {
      paste(strwrap(rotulo, width = 24), collapse = "\n")
    }, character(1), USE.NAMES = FALSE)
    marcados <- ifelse(lado_casa, partidas$home_score, partidas$away_score)
    sofridos <- ifelse(lado_casa, partidas$away_score, partidas$home_score)
    jogos <- nrow(partidas)
    maior_placar <- max(1L, marcados, sofridos)
    espaco_placar <- max(1.2, maior_placar * 0.35)
    limite <- maior_placar + espaco_placar + 0.45
    meia_altura <- min(0.23, jogos / 12)
    cor_marcados <- "#087D71"
    cor_sofridos <- "#B63E32"
    
    quadro <- data.frame(
      linha = rev(seq_len(jogos)),
      marcados = marcados,
      sofridos = sofridos,
      placar = paste(marcados, "×", sofridos)
    )
    
    ggplot(quadro) +
      geom_hline(yintercept = seq_len(jogos) - 0.5, colour = "#E4E9ED", linewidth = 0.4) +
      geom_rect(
        aes(xmin = -espaco_placar - marcados, xmax = -espaco_placar,
            ymin = linha - meia_altura, ymax = linha + meia_altura),
        fill = cor_marcados
      ) +
      geom_rect(
        aes(xmin = espaco_placar, xmax = espaco_placar + sofridos,
            ymin = linha - meia_altura, ymax = linha + meia_altura),
        fill = cor_sofridos
      ) +
      geom_text(aes(x = 0, y = linha, label = placar),
                colour = "#223340", fontface = "bold", size = 4.6) +
      annotate("text", x = -(limite + espaco_placar) / 2, y = jogos + 0.66,
               label = "Marcados", colour = cor_marcados, fontface = "bold", size = 4.05) +
      annotate("text", x = (limite + espaco_placar) / 2, y = jogos + 0.66,
               label = "Sofridos", colour = cor_sofridos, fontface = "bold", size = 4.05) +
      scale_x_continuous(limits = c(-limite, limite), breaks = NULL, expand = expansion(mult = 0)) +
      scale_y_continuous(
        breaks = seq_len(jogos), labels = rev(rotulos),
        limits = c(0.42, jogos + 1.18),
        expand = expansion(mult = 0)
      ) +
      labs(title = paste(traduzir_selecao_gols(selecao), "—", input$edicao_gols), x = NULL, y = NULL) +
      theme_minimal(base_size = 14) +
      theme(
        panel.grid = element_blank(),
        axis.text.y = element_text(colour = "#223340", margin = margin(r = 9)),
        plot.title.position = "plot",
        plot.title = element_text(face = "bold", colour = "#223340", margin = margin(b = 8)),
        plot.margin = margin(10, 16, 8, 10)
      )
  })
  
  # Tabela de gols por seleção na edição.
  
  output$tabela_posicoes_edicao <- renderTable({
    df_c <- classificacao_edicao_gols()
    data.frame(
      `Posição` = df_c$posicao_rotulo,
      `Seleção` = df_c$selecao_pt,
      `Gols marcados` = df_c$gols_marcados,
      `Gols sofridos` = df_c$gols_sofridos,
      `Saldo de gols` = df_c$saldo_gols,
      check.names = FALSE
    )
  }, striped = TRUE, hover = TRUE, spacing = "xs", align = "c", width = "100%")
  
}

shinyApp(ui = ui, server = server)
