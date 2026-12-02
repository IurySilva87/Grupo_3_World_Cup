gols_copas_ui <- function(id, m_df) {
  ns <- NS(id)
  nav_panel(
    "Gols em Copas",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 290,
        selectInput(
          inputId = ns("edicao_gols"),
          label = "Edição da Copa (Ano - País-Sede):",
          choices = NULL
        ),
        card(
          fill = FALSE,
          class = "mt-2 text-center",
          card_body(class = "p-3", uiOutput(ns("bandeiras_gols_ui")))
        )
      ),

      layout_columns(
        col_widths = c(6, 6),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 0.80rem; font-weight: 600;",
            "Total de Gols da Copa"
          ),
          value = div(
            style = "text-align: center; width: 100%; font-size: 1.6rem; font-weight: 700; line-height: 1.15;",
            textOutput(ns("kpi_total_gols_copa"))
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
            textOutput(ns("kpi_media_gols_jogo"))
          ),
          showcase = bs_icon("bar-chart-fill"),
          theme = "info",
          max_height = "95px"
        )
      ),

      layout_columns(
        col_widths = breakpoints(sm = c(12, 12), lg = c(6, 6)),
        fill = FALSE,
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
            div(
              class = "position-relative",
              plotOutput(
                ns("grafico_media_gols"), height = "380px",
                hover = hoverOpts(ns("hover_media_gols"), delay = 65, delayType = "throttle")
              ),
              uiOutput(ns("detalhes_hover_media_gols"))
            ),
            uiOutput(ns("resumo_media_gols"), role = "status")
          )
        ),
        placares_copas_card(ns)
      ),

      card(
        fill = FALSE,
        card_body(
          radioButtons(
            ns("modo_media_gols"), "Exibição dos dois gráficos",
            choices = c("Até a edição" = "progressivo", "Só esta edição" = "individual"),
            selected = "progressivo", inline = TRUE
          ),
          local({
            anos <- sort(unique(as.integer(m_df$year)))
            primeiro_ano <- anos[1]
            ultimo_ano <- tail(anos, 1)
            div(
              div(
                class = "d-flex justify-content-between align-items-baseline mb-1",
                tags$label(`for` = ns("deslizar_media_gols"), "Edição exibida nos gráficos"),
                tags$output(id = ns("ano_visivel_media_gols"), `for` = ns("deslizar_media_gols"),
                            class = "fw-semibold", ultimo_ano)
              ),
              tags$input(
                id = ns("deslizar_media_gols"), class = "form-range", type = "range",
                min = 0, max = length(anos) - 1L, step = 1, value = length(anos) - 1L,
                `data-anos` = paste(anos, collapse = ","),
                `data-rotulo` = ns("ano_visivel_media_gols"),
                `data-entrada` = ns("edicao_media_gols"),
                `aria-valuetext` = paste("Copa de", ultimo_ano),
                oninput = paste(
                  "const ano = Number(this.dataset.anos.split(',')[Number(this.value)]);",
                  "document.getElementById(this.dataset.rotulo).value = ano;",
                  "this.setAttribute('aria-valuetext', 'Copa de ' + ano);",
                  "Shiny.setInputValue(this.dataset.entrada, ano);"
                )
              ),
              div(
                class = "d-flex justify-content-between small text-muted mb-2",
                `aria-hidden` = "true",
                span(primeiro_ano), span(ultimo_ano)
              )
            )
          })
        ),
        card_footer("Gols no tempo regulamentar e na prorrogação. Cobranças da disputa por pênaltis ficam fora dos placares.")
      ),

      card(
        full_screen = TRUE,
        card_header("Classificação na edição"),
        tags$style(HTML(sprintf(
          "#%s th { position: sticky; top: 0; background: var(--bs-body-bg); z-index: 1; }",
          ns("tabela_gols_selecoes")
        ))),
        div(
          style = "max-height: 430px; overflow: auto; scrollbar-gutter: stable;",
          tabindex = "0",
          `aria-label` = "Tabela de classificação por fase alcançada",
          tableOutput(ns("tabela_gols_selecoes"))
        ),
        card_footer("1º a 4º conforme o resultado da Copa. As demais faixas indicam a fase alcançada, com as seleções em ordem alfabética dentro de cada faixa.")
      )
    )
  )
}

gols_copas_server <- function(id, wc_df, m_df) {
  moduleServer(id, function(input, output, session) {
    # 1. Popular lista suspensa "Ano - País-Sede"

    observe({
      req(nrow(wc_df) > 0)
      df_ord <- wc_df %>% dplyr::arrange(dplyr::desc(year))
      labels_gols <- paste(df_ord$year, "-", traduzir_pais_sede(df_ord$host, separador = " - "))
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

    # Bandeiras das sedes por edição selecionada

    output$bandeiras_gols_ui <- renderUI({
      req(input$edicao_gols)
      ano_sel <- as.numeric(input$edicao_gols)

      host <- wc_df$host[wc_df$year == ano_sel][1]
      req(!is.na(host), nzchar(host))
      bandeiras_pais_sede(host)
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
      if (length(ano) == 1L && ano %in% anos) as.integer(ano) else max(anos)
    })

    dados_detalhes <- function(r) {
      decimal <- function(x) format(x, trim = TRUE, decimal.mark = ",")
      intervalo <- if (r$inferior == r$superior) {
        decimal(r$inferior)
      } else {
        paste(decimal(r$inferior), "a", decimal(r$superior))
      }
      c("Jogos" = r$jogos, "Total de gols" = r$total,
        "Média" = formatC(r$media, format = "f", digits = 2, decimal.mark = ","),
        "Mediana" = decimal(r$mediana), "Faixa central" = paste(intervalo, "gols"))
    }

    edicoes_exibidas <- reactive({
      ano <- ano_consultado()
      if (identical(input$modo_media_gols, "individual")) ano else {
        resumo_historico_gols$year[resumo_historico_gols$year <= ano]
      }
    })

    placares <- placares_copas_server(input, output, m_df, wc_df, ano_consultado, edicoes_exibidas)

    output$resumo_media_gols <- renderUI({
      r <- resumo_historico_gols[resumo_historico_gols$year == ano_consultado(), ]
      d <- dados_detalhes(r)
      div(
        class = "border rounded bg-white text-dark text-center fw-bold mx-auto px-3 py-2",
        style = "width: fit-content; max-width: 100%;",
        div(class = "mb-1", paste("Copa de", r$year)),
        div(
          class = "d-flex flex-wrap justify-content-center column-gap-3 row-gap-1",
          span(paste(d[["Jogos"]], "jogos")), span(paste(d[["Total de gols"]], "gols")),
          span(paste("Média:", d[["Média"]])), span(paste("Mediana:", d[["Mediana"]])),
          span(paste("Faixa central:", d[["Faixa central"]]))
        )
      )
    })

    edicao_em_foco <- reactive({
      hover <- input$hover_media_gols
      req(is.numeric(hover$x), is.finite(hover$x), is.numeric(hover$y), is.finite(hover$y))
      anos <- edicoes_exibidas()
      distancia <- abs(anos - hover$x)
      limite <- if (identical(input$modo_media_gols, "individual")) 0.18 else 1.8
      req(min(distancia) <= limite)
      anos[which.min(distancia)]
    })

    output$detalhes_hover_media_gols <- renderUI({
      ano <- edicao_em_foco()
      hover <- input$hover_media_gols
      req(is.numeric(hover$coords_css$x), is.finite(hover$coords_css$x),
          is.numeric(hover$coords_css$y), is.finite(hover$coords_css$y))
      r <- resumo_historico_gols[resumo_historico_gols$year == ano, ]
      d <- dados_detalhes(r)
      names(d)[names(d) == "Média"] <- "Média de gols por jogo"

      escala <- hover$img_css_ratio
      painel <- hover$range
      dominio <- hover$domain
      guia <- NULL
      medidas <- unlist(list(escala$x, escala$y, painel$left, painel$right, painel$top,
                             painel$bottom, dominio$left, dominio$right))
      if (length(medidas) == 8L && all(is.finite(medidas)) &&
          all(c(escala$x, escala$y) > 0) && dominio$right > dominio$left) {
        proporcao <- (ano - dominio$left) / (dominio$right - dominio$left)
        x <- (painel$left + proporcao * (painel$right - painel$left)) / escala$x
        guia <- span(
          `aria-hidden` = "true",
          class = "position-absolute border-start border-secondary opacity-50",
          style = sprintf("pointer-events: none; left: %.1fpx; top: %.1fpx; height: %.1fpx;",
                          x, painel$top / escala$y, (painel$bottom - painel$top) / escala$y)
        )
      }

      tagList(
        guia,
        div(
          role = "tooltip",
          class = "position-absolute border rounded shadow-sm bg-white text-dark small px-3 py-2",
          style = sprintf(paste0(
            "pointer-events: none; z-index: 3; width: min(252px, calc(100%% - 12px)); ",
            "left: clamp(6px, %.1fpx, calc(100%% - 258px)); ",
            "top: clamp(6px, %.1fpx, calc(100%% - 160px));"), hover$coords_css$x + 13, hover$coords_css$y - 24),
          div(class = "fw-bold mb-1", paste("Copa de", ano)),
          lapply(names(d), function(rotulo) {
            div(class = "d-flex justify-content-between gap-2",
                span(rotulo), strong(class = "text-end", d[[rotulo]]))
          })
        )
      )
    })

    output$grafico_media_gols <- renderPlot({
      anos <- resumo_historico_gols$year
      ano <- ano_consultado()
      individual <- identical(input$modo_media_gols, "individual")
      selecionada <- resumo_historico_gols[anos == ano, ]
      edicoes_visiveis <- edicoes_exibidas()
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

    edicao_selecionada <- reactive({
      req(input$edicao_gols)
      i <- match(as.numeric(input$edicao_gols), wc_df$year)
      req(!is.na(i))
      wc_df[i, , drop = FALSE]
    })

    classificacao_edicao_gols <- reactive({
      edicao <- edicao_selecionada()
      partidas <- filter(m_df, year == edicao$year)
      classificar_selecoes_por_fase(partidas, edicao)
    })

    output$kpi_total_gols_copa <- renderText({
      format(edicao_selecionada()$goals_scored, big.mark = ".", decimal.mark = ",")
    })

    output$kpi_media_gols_jogo <- renderText({
      edicao <- edicao_selecionada()
      formatC(edicao$goals_scored / edicao$games, format = "f", digits = 2, decimal.mark = ",")
    })

    output$tabela_gols_selecoes <- renderTable({
      df <- classificacao_edicao_gols()
      data.frame(
        `Colocação ou faixa` = df$colocacao,
        `Seleção` = df$selecao_pt,
        `Gols marcados` = df$gols_marcados,
        `Gols sofridos` = df$gols_sofridos,
        `Saldo de gols` = df$saldo_gols,
        check.names = FALSE
      )
    }, striped = TRUE, hover = TRUE, spacing = "xs", align = "c", width = "100%", digits = 0)
  })
}

classificar_selecoes_por_fase <- function(partidas, edicao) {
  fase <- trimws(partidas$stage)
  # Em 1974, 1978 e 1982, os grupos da segunda fase são identificados por letras.
  ordem <- case_when(
    fase %in% c("Final", "Third place", "Final Round") ~ 5L,
    fase == "Semifinals" ~ 4L,
    fase == "Quarterfinals" ~ 3L,
    fase == "Round of 16" ~ 2L,
    edicao$year %in% c(1974L, 1978L, 1982L) & grepl("^Group [A-D]$", fase) ~ 2L,
    startsWith(fase, "Group ") ~ 1L
  )
  stopifnot(!anyNA(ordem))

  # A tradução também uniformiza aliases como USA e United States.
  primeiros <- traduzir_selecao(unlist(edicao[c("winner", "second", "third", "fourth")],
                                       use.names = FALSE))
  selecoes <- bind_rows(
    transmute(partidas, selecao = home_team, marcados = home_score, sofridos = away_score, fase = ordem),
    transmute(partidas, selecao = away_team, marcados = away_score, sofridos = home_score, fase = ordem)
  ) %>%
    group_by(selecao) %>%
    summarise(
      gols_marcados = sum(marcados),
      gols_sofridos = sum(sofridos),
      fase = max(fase),
      .groups = "drop"
    ) %>%
    mutate(
      selecao_pt = traduzir_selecao(selecao),
      saldo_gols = gols_marcados - gols_sofridos,
      posicao = match(selecao_pt, primeiros)
    )
  stopifnot(setequal(stats::na.omit(selecoes$posicao), seq_along(primeiros)))

  # Ordenação em português, com acentos tratados como suas letras-base.
  selecoes %>%
    arrange(is.na(posicao), posicao, desc(fase),
            chartr("áàâãéêíóôõúüç", "aaaaeeiooouuc", tolower(selecao_pt))) %>%
    mutate(linha = row_number()) %>%
    group_by(posicao, fase) %>%
    mutate(colocacao = if (n() == 1L) paste0(linha, "º") else {
      paste0(min(linha), "º–", max(linha), "º")
    }) %>%
    ungroup()
}
