publico_copas_ui <- function(id, wc_df) {
  ns <- NS(id)
  anos <- sort(wc_df$year)
  rotulos <- paste(wc_df$year, "·", traduzir_pais_sede(wc_df$host, " e "))
  ordem <- order(wc_df$year, decreasing = TRUE)

  # O controle percorre as edições reais e envia ao servidor o índice começando em zero.
  barra <- htmltools::tagQuery(sliderInput(
    ns("barra"), "Edição em foco", min = 0, max = length(anos) - 1L,
    value = length(anos) - 1L, step = 1L, sep = "", ticks = FALSE, width = "100%"
  ))$find("input")$addAttrs(`data-values` = paste(anos, collapse = ","))$allTags()

  nav_panel(
    "Público nas Copas",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 270,
        selectInput(ns("edicao"), "Edição da Copa",
                    choices = setNames(wc_df$year[ordem], rotulos[ordem]),
                    selected = max(anos)),
        card(fill = FALSE, class = "mt-2 text-center",
             card_body(class = "p-3", uiOutput(ns("bandeiras"))))
      ),
      tags$style(HTML(sprintf(
        "#%s .irs-bar, #%s .irs-handle {background:#D5A326; border-color:#D5A326;}
         #%s .irs-single {background:#D5A326; color:#29220D;}
         #%s .irs-single::before {border-top-color:#D5A326;}
         #%s .value-box-area {align-items:center; text-align:center;}",
        ns("controle"), ns("controle"), ns("controle"), ns("controle"), ns("indicadores")
      ))),
      layout_columns(
        id = ns("indicadores"),
        col_widths = breakpoints(sm = c(12, 12, 12), md = c(4, 4, 4)),
        value_box("Público total", textOutput(ns("total"), inline = TRUE),
                  textOutput(ns("edicoes"), inline = TRUE), theme = "primary", fill = FALSE),
        value_box("Público médio por partida", textOutput(ns("media"), inline = TRUE),
                  textOutput(ns("jogos"), inline = TRUE), theme = "info", fill = FALSE),
        value_box("Maior público em uma edição", textOutput(ns("maior"), inline = TRUE),
                  textOutput(ns("sede_maior"), inline = TRUE), theme = "success", fill = FALSE)
      ),
      layout_columns(
        col_widths = breakpoints(sm = c(12, 12), lg = c(6, 6)), fill = FALSE,
        card(
          full_screen = TRUE,
          card_header("Público total por edição"),
          card_body(plotly::plotlyOutput(ns("grafico_total"), height = "330px")),
          card_footer("Público somado ao longo dos jogos de cada Copa.")
        ),
        card(
          full_screen = TRUE,
          card_header("Público médio por partida"),
          card_body(plotly::plotlyOutput(ns("grafico_media"), height = "330px")),
          card_footer("Público total da Copa dividido pelo número de jogos.")
        )
      ),
      card(
        fill = FALSE,
        card_body(
          id = ns("controle"),
          radioButtons(ns("modo"), "Exibição dos dois gráficos e da tabela",
                       choices = c("Até a edição" = "acumulado", "Só esta edição" = "individual"),
                       selected = "acumulado", inline = TRUE),
          barra
        )
      ),
      card(
        full_screen = TRUE,
        card_header("Público por edição", textOutput(ns("recorte_tabela"), inline = TRUE)),
        card_body(uiOutput(ns("tabela"))),
        card_footer("A média geral divide o público total do recorte pela soma dos jogos.")
      )
    )
  )
}

publico_copas_server <- function(id, wc_df) {
  copas <- arrange(wc_df, year) |>
    mutate(sede = traduzir_pais_sede(host, " e "),
           media = attendance / games)
  anos <- copas$year
  azul <- "#387CAC"
  verde <- "#087D71"
  dourado <- "#D5A326"
  numero <- function(x) formatC(x, format = "f", digits = 0, big.mark = ".", decimal.mark = ",")

  moduleServer(id, function(input, output, session) {
    ano_em_foco <- reactiveVal(max(anos))
    observeEvent(input$edicao, {
      indice <- match(input$edicao, anos) - 1L
      req(!is.na(indice))
      ano_em_foco(anos[indice + 1L])
      if (!isTRUE(input$barra == indice)) updateSliderInput(session, "barra", value = indice)
    })
    observeEvent(input$barra, {
      req(input$barra %in% (seq_along(anos) - 1L))
      ano <- anos[input$barra + 1L]
      ano_em_foco(ano)
      if (!isTRUE(input$edicao == as.character(ano))) {
        updateSelectInput(session, "edicao", selected = as.character(ano))
      }
    })

    dados_recorte <- reactive({
      ano <- ano_em_foco()
      if (identical(input$modo, "individual")) return(filter(copas, year == ano))
      filter(copas, year <= ano)
    })
    resumo <- reactive({
      d <- dados_recorte()
      total <- sum(d$attendance)
      jogos <- sum(d$games)
      list(total = total, jogos = jogos, media = total / jogos, edicoes = nrow(d),
           recordes = filter(d, attendance == max(attendance)))
    })

    output$bandeiras <- renderUI(bandeiras_pais_sede(copas$host[match(ano_em_foco(), anos)]))
    output$total <- renderText(numero(resumo()$total))
    output$media <- renderText(numero(resumo()$media))
    output$edicoes <- renderText({
      n <- resumo()$edicoes
      if (n == 1L) "1 edição" else paste(n, "edições")
    })
    output$jogos <- renderText(paste("Calculado sobre", numero(resumo()$jogos), "jogos"))
    output$maior <- renderText(numero(resumo()$recordes$attendance[1]))
    output$sede_maior <- renderText({
      d <- resumo()$recordes
      paste(paste(d$year, "·", d$sede), collapse = " | ")
    })

    grafico <- function(metrica) {
      d <- dados_recorte()
      selecionada <- d$year == ano_em_foco()
      valor <- d[[metrica]]
      total <- metrica == "attendance"
      cor <- if (total) azul else verde
      escala <- if (total) 1e6 else 1e3
      passo <- if (total) 1 else 20
      unidade <- if (total) " mi" else " mil"
      limite <- max(copas[[metrica]]) * 1.2
      marcas <- seq(0, limite / escala, by = passo)
      unico <- identical(input$modo, "individual")
      texto <- ifelse(selecionada, paste(d$year, "·", numero(valor)), "")
      dica <- paste0("<b>", d$year, " · ", htmltools::htmlEscape(d$sede), "</b><br>",
                     numero(d$attendance), " de público total<br>", d$games, " jogos<br>",
                     numero(d$media), " por partida")
      fig <- plotly::plot_ly(x = d$year, y = valor, hovertext = dica,
                             hovertemplate = "%{hovertext}<extra></extra>")
      if (total) {
        fig <- plotly::add_bars(fig, width = 2.6, marker = list(color = ifelse(selecionada, dourado, cor)),
                                text = texto, textposition = "outside",
                                textfont = list(color = "#293B4B", size = 12), cliponaxis = FALSE)
      } else {
        fig <- plotly::add_trace(
          fig, type = "scatter", mode = "lines+markers+text", line = list(color = cor, width = 2),
          marker = list(color = ifelse(selecionada, dourado, cor),
                        size = ifelse(selecionada, 11, 6), line = list(color = "white", width = 1)),
          text = texto, textposition = "top center", textfont = list(color = "#293B4B", size = 12)
        )
      }
      fig |>
        plotly::layout(
          showlegend = FALSE, font = list(color = "#293B4B"),
          xaxis = list(title = "Edição da Copa", type = "linear", tickmode = "array",
                       tickvals = if (unico) ano_em_foco() else anos[unique(round(seq(1, length(anos), length.out = 5)))],
                       range = if (unico) ano_em_foco() + c(-5, 5) else range(anos) + c(-3, 4),
                       showgrid = FALSE, fixedrange = TRUE),
          yaxis = list(title = "", tickvals = marcas * escala,
                       ticktext = ifelse(marcas == 0, "0", paste0(marcas, unidade)),
                       range = c(0, limite), gridcolor = "#DDE5EB", fixedrange = TRUE),
          margin = list(l = 52, r = 15, t = 19, b = 50)
        ) |>
        plotly::config(displayModeBar = FALSE)
    }
    output$grafico_total <- plotly::renderPlotly(grafico("attendance"))
    output$grafico_media <- plotly::renderPlotly(grafico("media"))

    output$recorte_tabela <- renderText({
      if (identical(input$modo, "individual")) return(paste("· Copa de", ano_em_foco()))
      paste("· Até", ano_em_foco(), "·", resumo()$edicoes,
            if (resumo()$edicoes == 1L) "edição no recorte" else "edições no recorte")
    })
    output$tabela <- renderUI({
      d <- arrange(dados_recorte(), desc(year))
      colunas <- c("Edição", "País-sede", "Seleções", "Jogos", "Público total", "Média por partida")
      div(
        class = "overflow-auto", style = "max-height: 295px;", tabindex = 0,
        role = "region", `aria-label` = "Público por edição da Copa",
        tags$table(
          class = "table table-striped table-sm align-middle text-center mb-0", style = "min-width: 575px;",
          tags$thead(
            class = "sticky-top",
            tags$tr(lapply(colunas, function(rotulo) tags$th(scope = "col", rotulo)))
          ),
          tags$tbody(lapply(seq_len(nrow(d)), function(i) {
            selecionada <- d$year[i] == ano_em_foco()
            tags$tr(
              style = if (selecionada) "--bs-table-bg:#FBF1D3; --bs-table-striped-bg:#FBF1D3; color:#293B4B; font-weight:600;",
              `aria-current` = if (selecionada) "true",
              tags$td(d$year[i]), tags$td(d$sede[i]), tags$td(d$teams[i]),
              tags$td(d$games[i]), tags$td(numero(d$attendance[i])), tags$td(numero(d$media[i]))
            )
          }))
        )
      )
    })
  })
}
