FASES_ESTREIA <- c("Fase de grupos", "Segunda fase de grupos", "Oitavas de final", "Quartas de final",
                   "4º lugar", "3º lugar", "Vice-campeã", "Campeã")

resumir_estreias_copas <- function(wc_df, m_df) {
  # Usa os mesmos formatos históricos e as mesmas posições da aba Gols em Copas.
  p <- bind_rows(
    transmute(m_df, year, selecao = home_team),
    transmute(m_df, year, selecao = away_team)
  ) |>
    count(year, selecao, name = "jogos")
  estreias <- p |>
    group_by(selecao) |>
    slice_min(year, n = 1L, with_ties = FALSE) |>
    ungroup()

  campanhas <- bind_rows(lapply(seq_len(nrow(wc_df)), function(i) {
    copa <- wc_df[i, , drop = FALSE]
    classificar_selecoes_por_fase(filter(m_df, year == copa$year), copa) |>
      mutate(year = copa$year)
  }))

  estreias |>
    left_join(campanhas, by = c("year", "selecao")) |>
    mutate(fase_estreia = case_when(
      posicao == 1L ~ "Campeã",
      posicao == 2L ~ "Vice-campeã",
      posicao == 3L ~ "3º lugar",
      posicao == 4L ~ "4º lugar",
      fase == 3L ~ "Quartas de final",
      fase == 2L & year %in% c(1974L, 1978L, 1982L) ~ "Segunda fase de grupos",
      fase == 2L ~ "Oitavas de final",
      fase == 1L ~ "Fase de grupos"
    )) |>
    arrange(desc(year), chartr("áàâãéêíóôõúüç", "aaaaeeiooouuc", tolower(selecao_pt)))
}

estreias_copas_ui <- function(id, anos) {
  ns <- NS(id)
  # O slider exibe os anos reais. O Shiny recebe índices de 0 a length(anos) - 1.
  periodo <- htmltools::tagQuery(sliderInput(
    ns("periodo"), "Período das Copas", min = 0, max = length(anos) - 1L,
    value = c(0, length(anos) - 1L), step = 1, sep = "", ticks = FALSE, width = "100%"
  ))$find("input")$addAttrs(`data-values` = paste(anos, collapse = ","))$allTags()

  nav_panel(
    "Estreias em Copas",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 280,
        selectInput(ns("edicao"), "Edição da Copa", choices = c("Todas as edições" = "TODAS")),
        uiOutput(ns("sede")),
        selectInput(ns("fase"), "Fase alcançada",
                    choices = c("Todas as fases" = "TODAS", FASES_ESTREIA))
      ),
      value_box("Estreantes no recorte", textOutput(ns("total_estreantes")),
                theme = "primary", max_height = "90px"),
      card(
        fill = FALSE,
        card_header("Participantes e estreantes por edição"),
        card_body(
          div(class = "overflow-auto", uiOutput(ns("painel_grafico"))),
          periodo
        ),
        card_footer("Escolha uma edição no seletor ou clique nas barras para filtrar a tabela. O filtro de fase se aplica à série de estreantes.")
      ),
      card(
        fill = FALSE,
        card_header("Campanha das seleções na estreia"),
        card_body(uiOutput(ns("tabela"))),
        card_footer("A estreia é a primeira Copa disputada na base. Seleções históricas aparecem separadamente.")
      )
    )
  )
}

estreias_copas_server <- function(id, wc_df, m_df) {
  copas <- arrange(wc_df, year)
  anos <- copas$year
  base_estreias <- resumir_estreias_copas(copas, m_df)

  moduleServer(id, function(input, output, session) {
    fonte_grafico <- session$ns("barras")
    ano_escolhido <- reactiveVal(NA_integer_)

    copas_periodo <- reactive({
      limites <- input$periodo
      if (is.null(limites)) return(copas)
      req(length(limites) == 2L, all(limites %in% (seq_along(anos) - 1L)))
      copas[seq.int(min(limites), max(limites)) + 1L, , drop = FALSE]
    })

    observeEvent(copas_periodo(), {
      edicoes <- arrange(copas_periodo(), desc(year))
      ano <- ano_escolhido()
      if (!ano %in% edicoes$year) {
        ano_escolhido(NA_integer_)
        ano <- NA_integer_
      }

      opcoes <- setNames(as.character(edicoes$year),
                         paste(edicoes$year, "·", traduzir_pais_sede(edicoes$host, " e ")))
      updateSelectInput(session, "edicao", choices = c("Todas as edições" = "TODAS", opcoes),
                        selected = if (is.na(ano)) "TODAS" else as.character(ano))
    })

    observeEvent(input$edicao, {
      if (identical(input$edicao, "TODAS")) {
        ano_escolhido(NA_integer_)
      } else {
        ano <- suppressWarnings(as.integer(input$edicao))
        if (ano %in% copas_periodo()$year) ano_escolhido(ano)
      }
    })

    observeEvent(plotly::event_data("plotly_click", source = fonte_grafico, priority = "event"), {
      ponto <- plotly::event_data("plotly_click", source = fonte_grafico, priority = "event")
      ano <- suppressWarnings(as.integer(ponto$x[1]))
      req(length(ano) == 1L, ano %in% copas_periodo()$year)
      proximo <- if (identical(ano, ano_escolhido())) NA_integer_ else ano
      ano_escolhido(proximo)
      updateSelectInput(session, "edicao", selected = if (is.na(proximo)) "TODAS" else as.character(proximo))
    })

    output$sede <- renderUI({
      ano <- ano_escolhido()
      req(!is.na(ano))
      host <- copas$host[match(ano, copas$year)]
      card(fill = FALSE, class = "mt-2 mb-3 text-center",
           card_body(class = "p-3", bandeiras_pais_sede(host)))
    })

    estreias_filtradas <- reactive({
      d <- filter(base_estreias, year %in% copas_periodo()$year)
      if (is.null(input$fase) || identical(input$fase, "TODAS")) d else filter(d, fase_estreia == input$fase)
    })

    output$total_estreantes <- renderText(nrow(estreias_filtradas()))

    resumo_grafico <- reactive({
      estreias <- estreias_filtradas() |>
        group_by(year) |>
        summarise(estreantes = n(), nomes = paste(selecao_pt, collapse = ", "), .groups = "drop")
      left_join(copas_periodo(), estreias, by = "year") |>
        mutate(
          estreantes = coalesce(estreantes, 0L),
          nomes = coalesce(nomes, ""),
          percentual = estreantes / teams
        )
    })

    output$painel_grafico <- renderUI({
      largura <- 76L + 38L * nrow(copas_periodo())
      div(style = sprintf("min-width: %dpx;", largura),
          plotly::plotlyOutput(session$ns("grafico"), height = "365px"))
    })

    grafico_estreias <- reactive({
      d <- resumo_grafico()
      edicoes <- as.character(d$year)
      proporcao <- scales::percent(d$percentual, accuracy = 0.01, decimal.mark = ",", trim = TRUE)
      proporcao <- sub(",00%", "%", proporcao, fixed = TRUE)
      destaque <- !is.na(ano_escolhido()) & d$year == ano_escolhido()
      # As cores distinguem as séries. A borda assinala a edição selecionada.
      borda <- list(color = "#293c4d", width = ifelse(destaque, 2, 0))
      detalhe <- paste0("<b>Copa de ", d$year, "</b><br>", d$teams, " seleções no total<br>",
                        d$estreantes, " estreantes no recorte (", proporcao, ")",
                        ifelse(nzchar(d$nomes), paste0("<br>", d$nomes), ""))
      fig <- plotly::plot_ly(source = fonte_grafico)
      fig <- plotly::add_bars(
        fig, x = edicoes, y = d$teams, name = "Total de seleções",
        marker = list(color = "#6688A3", line = borda), hovertext = detalhe,
        hovertemplate = "%{hovertext}<extra></extra>"
      )
      fig <- plotly::add_bars(
        fig, x = edicoes, y = d$estreantes, name = "Estreantes no recorte",
        marker = list(color = "#D6A125", line = borda), hovertext = detalhe,
        hovertemplate = "%{hovertext}<extra></extra>",
        text = proporcao, textposition = "outside", textfont = list(color = "#000000"),
        cliponaxis = FALSE
      )
      fig |>
        plotly::layout(
          barmode = "group", bargap = 0.24, clickmode = "event",
          hovermode = "closest", font = list(color = "#293c4d"),
          xaxis = list(title = "Edição da Copa", type = "category",
                       categoryorder = "array", categoryarray = edicoes,
                       tickmode = "array", tickvals = edicoes, ticktext = edicoes,
                       tickangle = 0, tickfont = list(size = 11), fixedrange = TRUE),
          yaxis = list(title = "", range = c(0, max(d$teams) * 1.16),
                       tickmode = "linear", dtick = if (max(d$teams) > 24L) 8 else 4,
                       gridcolor = "#e0e7eb", fixedrange = TRUE),
          annotations = list(list(text = "Número de seleções", x = 0, y = 1,
                                  xref = "paper", yref = "paper", xanchor = "left", yanchor = "bottom",
                                  showarrow = FALSE, yshift = 6)),
          legend = list(orientation = "h", x = 0, y = 1.12, yanchor = "bottom"),
          margin = list(l = 43, r = 16, t = 75, b = 55)
        ) |>
        plotly::config(displayModeBar = FALSE) |>
        plotly::event_register("plotly_click")
    })
    output$grafico <- plotly::renderPlotly(grafico_estreias())

    dados_tabela <- reactive({
      ano <- ano_escolhido()
      d <- estreias_filtradas()
      if (is.na(ano)) d else filter(d, year == ano)
    })

    output$tabela <- renderUI({
      d <- dados_tabela()
      ano <- ano_escolhido()
      titulo <- if (is.na(ano)) "Todas as edições do período" else paste("Copa de", ano)
      div(
        p(class = "small text-muted mb-2", titulo, "·",
          paste(nrow(d), if (nrow(d) == 1L) "seleção" else "seleções")),
        if (!nrow(d)) {
          p("Nenhuma estreia corresponde a este recorte.")
        } else {
          colunas <- c("Seleção", "Estreia", "Fase alcançada", "Jogos", "Gols marcados", "Gols sofridos")
          div(
            class = "overflow-auto",
            style = "max-height: 265px;",
            role = "region", tabindex = 0, `aria-label` = "Campanhas de estreia em Copas",
            tags$table(
              class = "table table-striped table-sm mb-0 text-center align-middle",
              style = "min-width: 590px;",
              tags$thead(
                class = "sticky-top bg-white",
                tags$tr(lapply(colunas, function(rotulo) tags$th(scope = "col", rotulo)))
              ),
              tags$tbody(lapply(seq_len(nrow(d)), function(i) {
                bandeira <- arquivo_bandeira_local(d$selecao[i])
                tags$tr(
                  tags$td(
                    class = "text-start text-nowrap",
                    if (!is.null(bandeira)) tags$img(
                      src = paste0("copas-bandeiras/retangulares/", bandeira),
                      alt = "", width = 26, class = "me-2"
                    ),
                    d$selecao_pt[i]
                  ),
                  tags$td(d$year[i]), tags$td(d$fase_estreia[i]), tags$td(d$jogos[i]),
                  tags$td(d$gols_marcados[i]), tags$td(d$gols_sofridos[i])
                )
              }))
            )
          )
        }
      )
    })
  })
}
