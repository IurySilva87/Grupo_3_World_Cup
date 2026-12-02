# ABA 6 - CAMPEÕES E FINAIS
#Gráfico 1: barras empilhadas das 4 primeiras colocações por seleção
#Gráfico 2: gráfico de halteres da performance em casa
#IDs e objetos começam com "a6_" pra não colidir com as outras abas 
# =============================================================================

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(plotly)
library(DT)

#leitura dos arquviso
if (!exists("preparar_dados_copas")) {
  source("code/01_read_data.R", encoding = "UTF-8")
  source("code/dados/auditoria_copas.R", encoding = "UTF-8")
}
a6_dados <- preparar_dados_copas()

# Junta as Alemanhas e faz "United States" virar "USA"
a6_padronizar <- function(x) {
  dplyr::recode(x, "West Germany" = "Germany", "United States" = "USA")
}

a6_copas <- a6_dados$worldcups |>
  mutate(across(c(winner, second, third, fourth), a6_padronizar))

a6_partidas <- a6_dados$wcmatches |>
  mutate(across(c(home_team, away_team), a6_padronizar),
         win_conditions = ifelse(is.na(win_conditions), "", win_conditions))

# -----------------------------------------------------------------------------
# 2. NOMES EM PORTUGUÊS E BANDEIRAS

a6_nomes_pt <- c(
  "Algeria" = "Argélia", "Angola" = "Angola", "Argentina" = "Argentina",
  "Australia" = "Austrália", "Austria" = "Áustria", "Belgium" = "Bélgica",
  "Bolivia" = "Bolívia", "Bosnia and Herzegovina" = "Bósnia e Herzegovina",
  "Brazil" = "Brasil", "Bulgaria" = "Bulgária", "Cameroon" = "Camarões",
  "Canada" = "Canadá", "Chile" = "Chile", "China PR" = "China",
  "Colombia" = "Colômbia", "Costa Rica" = "Costa Rica", "Croatia" = "Croácia",
  "Cuba" = "Cuba", "Czech Republic" = "República Tcheca",
  "Czechoslovakia" = "Tchecoslováquia", "Denmark" = "Dinamarca",
  "Dutch East Indies" = "Índias Orientais Holandesas",
  "East Germany" = "Alemanha Oriental", "Ecuador" = "Equador",
  "Egypt" = "Egito", "El Salvador" = "El Salvador", "England" = "Inglaterra",
  "FR Yugoslavia" = "RF Iugoslávia", "France" = "França",
  "Germany" = "Alemanha", "Ghana" = "Gana", "Greece" = "Grécia",
  "Haiti" = "Haiti", "Honduras" = "Honduras", "Hungary" = "Hungria",
  "Iceland" = "Islândia", "Iran" = "Irã", "Iraq" = "Iraque",
  "Israel" = "Israel", "Italy" = "Itália", "Ivory Coast" = "Costa do Marfim",
  "Jamaica" = "Jamaica", "Japan" = "Japão", "Kuwait" = "Kuwait",
  "Mexico" = "México", "Morocco" = "Marrocos", "Netherlands" = "Holanda",
  "New Zealand" = "Nova Zelândia", "Nigeria" = "Nigéria",
  "North Korea" = "Coreia do Norte", "Northern Ireland" = "Irlanda do Norte",
  "Norway" = "Noruega", "Panama" = "Panamá", "Paraguay" = "Paraguai",
  "Peru" = "Peru", "Poland" = "Polônia", "Portugal" = "Portugal",
  "Republic of Ireland" = "Irlanda", "Romania" = "Romênia",
  "Russia" = "Rússia", "Saudi Arabia" = "Arábia Saudita",
  "Scotland" = "Escócia", "Senegal" = "Senegal", "Serbia" = "Sérvia",
  "Serbia and Montenegro" = "Sérvia e Montenegro", "Slovakia" = "Eslováquia",
  "Slovenia" = "Eslovênia", "South Africa" = "África do Sul",
  "South Korea" = "Coreia do Sul", "Soviet Union" = "União Soviética",
  "Spain" = "Espanha", "Sweden" = "Suécia", "Switzerland" = "Suíça",
  "Togo" = "Togo", "Trinidad and Tobago" = "Trinidad e Tobago",
  "Tunisia" = "Tunísia", "Turkey" = "Turquia", "Ukraine" = "Ucrânia",
  "United Arab Emirates" = "Emirados Árabes Unidos", "USA" = "Estados Unidos",
  "Uruguay" = "Uruguai", "Wales" = "País de Gales",
  "Yugoslavia" = "Iugoslávia", "Zaire" = "Zaire"
)

# Tradução do vetor de nomes
a6_nome <- function(x) {
  unname(ifelse(x %in% names(a6_nomes_pt), a6_nomes_pt[x], x))
}

# Códigos de bandeira das seleções campeãs
a6_bandeiras <- c("Uruguay" = "uy", "Italy" = "it", "Germany" = "de",
                  "Brazil" = "br", "England" = "gb-eng", "Argentina" = "ar",
                  "France" = "fr", "Spain" = "es")

# Cores das colocações
a6_cores_podio  <- c("#D4AF37", "#C0C0C0", "#CD7F32", "#7B4A2D")
a6_nomes_podio  <- c("1º lugar (campeão)", "2º lugar (vice)",
                     "3º lugar", "4º lugar")
# Versões claras das mesmas cores (fundo das células da tabela)
a6_cores_claras <- c("#F6E7A8", "#E6E6E6", "#EBC39C", "#D9BFAE")

# -----------------------------------------------------------------------------
# 3. PARTICIPAÇÕES E COLOCAÇÕES
# Participações: seleções que aparecem nos jogos (wcmatches)
# Colocações: 1º ao 4º lugar (worldcups). Quem não está entre os 4 primeiros 
# recebe o código 5 = "Fora do top 4".

# Os 4 primeiros oficiais de cada Copa
a6_top4 <- a6_copas |>
  select(year, winner, second, third, fourth) |>
  pivot_longer(-year, names_to = "pos_nome", values_to = "team") |>
  mutate(pos_top = match(pos_nome, c("winner", "second", "third", "fourth")))

# Uma linha por seleção por Copa disputada
a6_participacoes <- bind_rows(
  a6_partidas |> select(year, team = home_team),
  a6_partidas |> select(year, team = away_team)
) |>
  distinct(year, team)

a6_colocacoes <- a6_participacoes |>
  left_join(a6_top4 |> select(year, team, pos_top), by = c("year", "team")) |>
  mutate(colocacao = as.integer(ifelse(is.na(pos_top), 5L, pos_top))) |>
  select(year, team, colocacao)

# Texto da colocação: "1º" a "4º" ou "Fora do top 4"
a6_texto_pos <- function(p) {
  ifelse(is.na(p), "-", ifelse(p <= 4, paste0(p, "º"), "Fora do top 4"))
}

# -----------------------------------------------------------------------------
# 4. ANFITRIÕES: colocação em casa x melhor colocação fora de casa

a6_sedes <- a6_copas |>
  select(year, host) |>
  separate_rows(host, sep = ",\\s*") |>         # 2002: Japão e Coreia do Sul
  mutate(team = a6_padronizar(host)) |>
  select(year, team)

a6_fora <- a6_colocacoes |>
  filter(team %in% a6_sedes$team) |>
  anti_join(a6_sedes, by = c("year", "team")) |>  # tira os anos em que foi sede
  group_by(team) |>
  summarise(melhor_fora = min(colocacao),
            top4_fora   = sum(colocacao <= 4),
            n_fora      = n(), .groups = "drop")

a6_anfitrioes <- a6_sedes |>
  left_join(a6_colocacoes |> select(year, team, pos_casa = colocacao),
            by = c("year", "team")) |>
  left_join(a6_fora, by = "team") |>
  mutate(rotulo = paste0(year, " · ", a6_nome(team))) |>
  arrange(year, team)

# Rótulos das edições para a caixa de seleção (ex.: "2002 - Japão e Coreia do Sul")
a6_rotulos_edicao <- a6_sedes |>
  group_by(year) |>
  summarise(rotulo = paste0(first(year), " - ",
                            paste(a6_nome(team), collapse = " e ")),
            .groups = "drop") |>
  arrange(desc(year))

a6_opcoes_edicao <- function(anos) {
  r <- a6_rotulos_edicao |> filter(year %in% anos)
  c("Todas as edições do período" = "todas",
    setNames(as.character(r$year), r$rotulo))
}

# -----------------------------------------------------------------------------
# 5. AUXILIARES
# -----------------------------------------------------------------------------
# Placar da final (ou do jogo decisivo do quadrangular de 1950)
a6_info_final <- function(ano) {
  campeao <- a6_copas$winner[a6_copas$year == ano]
  vice    <- a6_copas$second[a6_copas$year == ano]
  f <- a6_partidas |> filter(year == ano, stage == "Final")
  if (ano == 1950) {
    f <- a6_partidas |>
      filter(year == 1950, stage == "Final Round",
             home_team %in% c(campeao, vice), away_team %in% c(campeao, vice))
  }
  f <- f[1, ]
  g_camp <- if (f$home_team == campeao) f$home_score else f$away_score
  g_vice <- if (f$home_team == campeao) f$away_score else f$home_score
  cond <- f$win_conditions
  extra <- if (grepl("penalties", cond)) {
    paste0("Pênaltis: ", sub(".*\\((.*)\\).*", "\\1", cond))
  } else if (grepl("AET", cond)) {
    "Após prorrogação"
  } else {
    "No tempo normal"
  }
  if (ano == 1950) extra <- "Jogo decisivo do quadrangular final"
  list(placar = paste0(g_camp, " x ", g_vice),
       detalhe = paste0(a6_nome(campeao), " x ", a6_nome(vice), " · ", extra))
}

# Tradução da tabela DT
a6_dt_pt <- list(
  sEmptyTable = "Nenhum registro encontrado",
  sInfo = "Mostrando de _START_ até _END_ de _TOTAL_ registros",
  sInfoEmpty = "Mostrando 0 até 0 de 0 registros",
  sInfoFiltered = "(filtrado de _MAX_ registros)",
  sLengthMenu = "Exibir _MENU_ resultados por página",
  sLoadingRecords = "Carregando...", sProcessing = "Processando...",
  sZeroRecords = "Nenhum registro encontrado",
  sSearch = "Pesquisar", searchPlaceholder = "Buscar registros",
  oPaginate = list(sNext = "Próximo", sPrevious = "Anterior",
                   sFirst = "Primeiro", sLast = "Último")
)

# Caixa de valor com título, valor e subtítulo dinâmicos
a6_caixa <- function(k, tema) {
  value_box(
    title = textOutput(paste0("a6_vb", k, "_tit"), inline = TRUE),
    value = textOutput(paste0("a6_vb", k, "_val"), inline = TRUE),
    tags$small(textOutput(paste0("a6_vb", k, "_sub"), inline = TRUE)),
    theme = tema, class = "a6-vb", fill = FALSE
  )
}

# =============================================================================
# 6. INTERFACE (UI)
# =============================================================================
aba6_ui <- function() {
  nav_panel(
    title = "Campeões e finais",
    tags$style(HTML("
      .a6-vb .value-box-area { align-items: center; text-align: center;
                               padding: .8rem .5rem; }
      .a6-vb .value-box-value { font-size: 1.7rem; line-height: 1.15; }
      .a6-vb .value-box-title { font-size: 1rem; }
      .a6-bandeira img { width: 120px; border-radius: 4px;
                         box-shadow: 0 1px 4px rgba(0,0,0,.25); margin: 4px; }
      .a6-nota { color: #6c757d; font-size: .9rem; }
    ")),
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 260,
        sliderInput("a6_periodo", "Período:",
                    min = 1930, max = 2018, value = c(1930, 2018),
                    step = 4, sep = ""),
        selectInput("a6_edicao", "Edição da Copa (Ano - País-Sede):",
                    choices = a6_opcoes_edicao(a6_copas$year),
                    selected = "todas"),
        card(
          class = "text-center",
          card_body(
            tags$small(class = "text-muted",
                       textOutput("a6_band_tit", inline = TRUE)),
            div(class = "a6-bandeira", uiOutput("a6_bandeira")),
            tags$b(textOutput("a6_band_nome", inline = TRUE))
          )
        )
      ),
      
      # Caixas de valor
      layout_column_wrap(
        width = 1/5, fill = FALSE,
        a6_caixa(1, "primary"), a6_caixa(2, "secondary"),
        a6_caixa(3, "success"), a6_caixa(4, "secondary"),
        a6_caixa(5, "info")
      ),
      
      # Os dois gráficos lado a lado
      layout_columns(
        col_widths = c(6, 6), fill = FALSE,
        card(
          full_screen = TRUE,
          card_header("Pódios por seleção (1º ao 4º lugar)"),
          card_body(plotlyOutput("a6_graf_podio", height = "560px")),
          card_footer(textOutput("a6_rodape_podio"))
        ),
        card(
          full_screen = TRUE,
          card_header("Fator casa: desempenho dos anfitriões"),
          card_body(
            tags$details(
              tags$summary("Como ler este gráfico?"),
              p(class = "a6-nota",
                "Cada linha é um país-sede. O ponto colorido é a colocação",
                "dele na Copa que sediou (dourado = campeão, prateado = vice,",
                "bronze = 3º, marrom = 4º, verde = fora do top 4). O círculo",
                "branco é a melhor colocação do mesmo país nas Copas que",
                "disputou fora de casa (1930-2018). Quanto mais à direita,",
                "melhor. As planilhas só trazem as colocações do 1º ao 4º",
                "lugar; as demais aparecem como \"Fora do top 4\".")
            ),
            plotlyOutput("a6_graf_casa", height = "520px")
          ),
          card_footer(textOutput("a6_rodape_casa"))
        )
      ),
      
      # Tabela
      card(
        card_header("Ranking histórico"),
        card_body(DTOutput("a6_tabela")),
        card_footer(
          class = "a6-nota",
          "Copas e colocações consideram apenas o período selecionado.",
          "As planilhas só informam as colocações do 1º ao 4º lugar.",
          "Alemanha inclui a Alemanha Ocidental."
        )
      )
    )
  )
}

# =============================================================================
# 7. SERVIDOR
# =============================================================================
aba6_server <- function(input, output, session) {
  
  a6_copas_per <- reactive({
    cp <- a6_copas |>
      filter(between(year, input$a6_periodo[1], input$a6_periodo[2]))
    validate(need(nrow(cp) > 0,
                  "Não houve Copa nesse período (1942 e 1946 foram canceladas)."))
    cp
  })
  
  # Edição escolhida (NA = todas)
  a6_ed <- reactive({
    if (is.null(input$a6_edicao) || input$a6_edicao == "todas") NA_integer_
    else as.integer(input$a6_edicao)
  })
  
  # Quando o período muda, a caixa de edições mostra só as Copas do período
  observeEvent(input$a6_periodo, {
    opcoes <- a6_opcoes_edicao(a6_copas_per()$year)
    atual  <- input$a6_edicao
    sel    <- if (!is.null(atual) && atual %in% opcoes) atual else "todas"
    updateSelectInput(session, "a6_edicao", choices = opcoes, selected = sel)
  }, ignoreInit = TRUE)
  
  # ---- Caixas de valor ------------------------------------------------------
  a6_caixas <- reactive({
    cp  <- a6_copas_per()
    ano <- a6_ed()
    
    if (is.na(ano)) {
      # Resumo do período
      tit <- cp |> count(winner, name = "n") |> filter(n == max(n))
      maior <- if (nrow(tit) <= 2) paste(a6_nome(tit$winner), collapse = " e ")
      else paste(nrow(tit), "empatadas")
      casa_camp <- a6_anfitrioes |>
        filter(year %in% cp$year, pos_casa == 1) |> nrow()
      finais <- a6_partidas |> filter(stage == "Final", year %in% cp$year)
      prorrog <- sum(finais$win_conditions != "")
      list(
        list(tit = "Maior campeão", val = maior,
             sub = paste0(max(tit$n), ifelse(max(tit$n) == 1, " título", " títulos"))),
        list(tit = "Seleções campeãs", val = n_distinct(cp$winner),
             sub = "diferentes no período"),
        list(tit = "Anfitriões campeões", val = casa_camp,
             sub = paste("em", nrow(cp), "edições")),
        list(tit = "Edições no período", val = nrow(cp),
             sub = paste(min(cp$year), "a", max(cp$year))),
        list(tit = "Finais além dos 90 min", val = prorrog,
             sub = paste("de", nrow(finais), "finais (prorrogação ou pênaltis)"))
      )
    } else {
      # Detalhes da edição escolhida
      cp1 <- a6_copas |> filter(year == ano)
      fin <- a6_info_final(ano)
      sede <- a6_rotulos_edicao$rotulo[a6_rotulos_edicao$year == ano]
      list(
        list(tit = "Campeão", val = a6_nome(cp1$winner), sub = sede),
        list(tit = "Vice-campeão", val = a6_nome(cp1$second), sub = ""),
        list(tit = "3º lugar", val = a6_nome(cp1$third), sub = ""),
        list(tit = "4º lugar", val = a6_nome(cp1$fourth), sub = ""),
        list(tit = if (ano == 1950) "Decisão" else "Placar da final",
             val = fin$placar, sub = fin$detalhe)
      )
    }
  })
  
  for (i in 1:5) local({
    k <- i
    output[[paste0("a6_vb", k, "_tit")]] <- renderText(a6_caixas()[[k]]$tit)
    output[[paste0("a6_vb", k, "_val")]] <- renderText(a6_caixas()[[k]]$val)
    output[[paste0("a6_vb", k, "_sub")]] <- renderText(a6_caixas()[[k]]$sub)
  })
  
  # ---- Bandeira na barra lateral -------------------------------------------
  a6_times_bandeira <- reactive({
    ano <- a6_ed()
    if (is.na(ano)) {
      a6_copas_per() |> count(winner) |> filter(n == max(n)) |> pull(winner)
    } else {
      a6_copas$winner[a6_copas$year == ano]
    }
  })
  
  output$a6_band_tit <- renderText({
    if (is.na(a6_ed())) "Maior campeão do período" else "Campeão da edição"
  })
  output$a6_band_nome <- renderText({
    paste(a6_nome(a6_times_bandeira()), collapse = ", ")
  })
  output$a6_bandeira <- renderUI({
    times <- a6_times_bandeira()
    lapply(times, function(t) {
      tags$img(src = paste0("https://flagcdn.com/w160/", a6_bandeiras[[t]], ".png"),
               alt = a6_nome(t), title = a6_nome(t))
    })
  })
  
  # ---- Gráfico 1: barras empilhadas ----------------------------------------
  a6_dados_podio <- reactive({
    a6_top4 |>
      filter(year %in% a6_copas_per()$year) |>
      group_by(team, pos_top) |>
      summarise(n = n(), anos = paste(sort(year), collapse = ", "),
                .groups = "drop") |>
      complete(team, pos_top = 1:4, fill = list(n = 0L, anos = "")) |>
      mutate(selecao = a6_nome(team))
  })
  
  output$a6_graf_podio <- renderPlotly({
    d <- a6_dados_podio()
    ano <- a6_ed()
    
    # Ordem: mais títulos, depois mais vices, mais 3º e mais 4º lugares
    ordem <- d |>
      select(selecao, pos_top, n) |>
      pivot_wider(names_from = pos_top, values_from = n, names_prefix = "p") |>
      arrange(desc(p1), desc(p2), desc(p3), desc(p4), selecao) |>
      pull(selecao)
    
    # Destaque: se uma edição foi escolhida, as outras seleções ficam claras
    destaque <- if (is.na(ano)) unique(d$team)
    else a6_top4$team[a6_top4$year == ano]
    d <- d |> mutate(opac = ifelse(team %in% destaque, 1, 0.25),
                     hover = paste0("<b>", selecao, "</b><br>",
                                    a6_nomes_podio[pos_top], ": ", n,
                                    ifelse(anos != "", paste0("<br>Anos: ", anos), "")))
    
    p <- plot_ly()
    for (k in 1:4) {
      dk <- d |> filter(pos_top == k)
      p <- p |> add_bars(
        data = dk, x = ~n, y = ~selecao, orientation = "h",
        name = a6_nomes_podio[k],
        marker = list(color = a6_cores_podio[k], opacity = dk$opac,
                      line = list(color = "white", width = 1)),
        hovertext = ~hover, hoverinfo = "text"
      )
    }
    p |>
      layout(
        barmode = "stack",
        font = list(family = "Lato"),
        xaxis = list(title = "Número de vezes", dtick = 1, gridcolor = "#ECF0F1"),
        yaxis = list(title = "", categoryorder = "array",
                     categoryarray = rev(ordem)),
        legend = list(orientation = "h", x = 0, y = 1.08,
                      traceorder = "normal"),
        margin = list(l = 10, r = 10, t = 10, b = 40)
      ) |>
      config(displaylogo = FALSE,
             modeBarButtonsToRemove = c("lasso2d", "select2d"))
  })
  
  output$a6_rodape_podio <- renderText({
    cp <- a6_copas_per()
    n_podio <- a6_top4 |> filter(year %in% cp$year) |> distinct(team) |> nrow()
    paste0(n_podio, " seleções terminaram entre as 4 primeiras e ",
           n_distinct(cp$winner), " foram campeãs entre ", min(cp$year),
           " e ", max(cp$year), ".")
  })
  
  # ---- Gráfico 2: anfitriões (halteres) -------------------------------------
  a6_dados_casa <- reactive({
    a6_anfitrioes |> filter(year %in% a6_copas_per()$year)
  })
  
  output$a6_graf_casa <- renderPlotly({
    d <- a6_dados_casa()
    ano <- a6_ed()
    
    d <- d |>
      mutate(
        cor  = ifelse(pos_casa <= 4, a6_cores_podio[pmin(pos_casa, 4)], "#18BC9C"),
        opac = if (is.na(ano)) 1 else ifelse(year == ano, 1, 0.25),
        hover = paste0(
          "<b>", rotulo, "</b><br>",
          "Em casa: ", a6_texto_pos(pos_casa), "<br>",
          ifelse(is.na(melhor_fora), "Sem outras participações",
                 paste0("Melhor fora de casa: ", a6_texto_pos(melhor_fora),
                        "<br>Top 4 fora de casa: ", top4_fora, " em ",
                        n_fora, " Copas"))
        )
      )
    d_fora <- d |> filter(!is.na(melhor_fora))
    
    plot_ly() |>
      add_segments(data = d_fora, x = ~pos_casa, xend = ~melhor_fora,
                   y = ~rotulo, yend = ~rotulo,
                   line = list(color = "#BDC3C7", width = 3),
                   hoverinfo = "none", showlegend = FALSE) |>
      # círculo branco maior: aparece como anel quando os dois pontos coincidem
      add_markers(data = d_fora, x = ~melhor_fora, y = ~rotulo,
                  name = "Melhor colocação fora de casa",
                  marker = list(size = 20, color = "white", opacity = d_fora$opac,
                                line = list(color = "#7B8A8B", width = 2)),
                  hovertext = ~hover, hoverinfo = "text") |>
      add_markers(data = d, x = ~pos_casa, y = ~rotulo,
                  name = "Em casa",
                  marker = list(size = 12, color = d$cor, opacity = d$opac,
                                line = list(color = "#2C3E50", width = 1)),
                  hovertext = ~hover, hoverinfo = "text") |>
      layout(
        font = list(family = "Lato"),
        xaxis = list(title = "Colocação final (mais à direita = melhor)",
                     range = c(5.5, 0.5), zeroline = FALSE,
                     tickvals = 1:5,
                     ticktext = c("1º", "2º", "3º", "4º", "Fora do top 4"),
                     gridcolor = "#ECF0F1"),
        yaxis = list(title = "", categoryorder = "array",
                     categoryarray = rev(d$rotulo)),
        legend = list(orientation = "h", x = 0, y = 1.08),
        margin = list(l = 10, r = 10, t = 10, b = 40)
      ) |>
      config(displaylogo = FALSE,
             modeBarButtonsToRemove = c("lasso2d", "select2d"))
  })
  
  output$a6_rodape_casa <- renderText({
    d <- a6_dados_casa()
    igualou <- sum(d$pos_casa <= 4 & d$pos_casa <= d$melhor_fora, na.rm = TRUE)
    paste0(sum(d$pos_casa == 1), " de ", nrow(d), " anfitriões foram campeões e ",
           sum(d$pos_casa <= 4), " terminaram entre os 4 primeiros. ",
           igualou, " chegaram ao top 4 em casa com campanha igual ou melhor ",
           "que a melhor que tiveram fora de casa.")
  })
  
  # ---- Tabela: ranking histórico -------------------------------------------
  output$a6_tabela <- renderDT({
    tab <- a6_colocacoes |>
      filter(year %in% a6_copas_per()$year) |>
      group_by(team) |>
      summarise(Copas = n(), melhor = min(colocacao), pior = max(colocacao),
                .groups = "drop") |>
      mutate(`Seleção` = a6_nome(team)) |>
      arrange(melhor, desc(Copas), `Seleção`) |>
      select(`Seleção`, `Copas (nº de participações)` = Copas,
             `Melhor colocação` = melhor, `Pior colocação` = pior)
    
    # Mostra "1º" ... "4º" ou "Fora do top 4", mas ordena pelo número
    render_pos <- JS(
      "function(data, type, row) {",
      "  if (type === 'display') { return data <= 4 ? data + 'º' : 'Fora do top 4'; }",
      "  return data;",
      "}"
    )
    
    datatable(
      tab, rownames = FALSE, filter = "top", selection = "none",
      class = "hover stripe",
      options = list(
        pageLength = 10, lengthMenu = c(10, 25, 50, 100),
        language = a6_dt_pt,
        columnDefs = list(
          list(targets = c(2, 3), render = render_pos),
          list(targets = 1:3, className = "dt-right")
        )
      )
    ) |>
      formatStyle("Melhor colocação",
                  backgroundColor = styleEqual(1:4, a6_cores_claras),
                  fontWeight = styleInterval(4, c("bold", "normal")))
  })
}
