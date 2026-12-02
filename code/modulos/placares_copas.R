# Cartão de frequência dos placares, com o mesmo recorte do boxplot.

placares_copas_card <- function(ns) {
  card(
    full_screen = TRUE,
    card_header("Placares mais comuns"),
    card_body(
      tags$details(
        class = "mb-3 border-bottom pb-3",
        tags$summary(class = "fw-semibold text-primary", "Como ler este gráfico?"),
        tags$ul(
          class = "mb-0 mt-2",
          tags$li(tags$strong("Cada bolha é um placar. "),
                  "No eixo horizontal fica o maior número de gols. No eixo vertical, o menor."),
          tags$li(tags$strong("Tamanho da bolha — número de jogos. "),
                  "As maiores mostram a porcentagem de jogos com aquele placar."),
          tags$li(tags$strong("Bolhas cinza na diagonal — empates. "),
                  "Os dois times marcaram o mesmo número de gols."),
          tags$li(tags$strong("Contorno verde — placar da final "),
                  "da edição exibida no gráfico ao lado.")
        )
      ),
      plotly::plotlyOutput(ns("grafico_placares"), height = "380px"),
      uiOutput(ns("resumo_placares"), role = "status")
    ),
    card_footer("Passe o mouse sobre uma bolha para ver a frequência. No modo Só esta edição, aparecem exemplos de jogos.")
  )
}

placares_copas_server <- function(input, output, m_df, wc_df,
                                  ano_consultado, edicoes_exibidas) {

  # O placar é ordenado do maior número de gols ao menor, inclusive em empates.
  placares_partidas <- m_df %>%
    transmute(
      year = as.integer(year),
      stage = trimws(stage),
      home_team, away_team, win_conditions,
      equipe_maior = ifelse(home_score >= away_score, home_team, away_team),
      equipe_menor = ifelse(home_score >= away_score, away_team, home_team),
      gols_maior = pmax(home_score, away_score),
      gols_menor = pmin(home_score, away_score)
    )

  # Em 1950, o jogo entre campeão e vice decidiu o quadrangular final.
  placar_da_final <- function(ano) {
    f <- placares_partidas %>% filter(year == ano, stage == "Final")
    if (ano == 1950L && nrow(f) == 0L) {
      decisao <- unlist(wc_df[wc_df$year == ano, c("winner", "second")], use.names = FALSE)
      f <- placares_partidas %>%
        filter(year == ano, stage == "Final Round",
               home_team %in% decisao, away_team %in% decisao)
    }
    head(f, 1L)
  }

  # Lista os jogos de um placar (usada no hover do modo "Só esta edição").
  lista_jogos <- function(equipe_maior, equipe_menor, gols_maior, gols_menor, limite = 6L) {
    txt <- paste(traduzir_selecao(equipe_maior), gols_maior, "×", gols_menor, traduzir_selecao(equipe_menor))
    txt <- htmltools::htmlEscape(txt)
    if (length(txt) > limite) {
      txt <- c(txt[seq_len(limite)], paste("e mais", length(txt) - limite, "jogos"))
    }
    paste(txt, collapse = "<br>")
  }

  pct_texto <- function(x) formatC(100 * x, format = "f", digits = 1, decimal.mark = ",")

  placares_visiveis <- reactive({
    individual <- identical(input$modo_media_gols, "individual")
    placares_partidas %>%
      filter(year %in% edicoes_exibidas()) %>%
      group_by(gols_maior, gols_menor) %>%
      summarise(
        jogos = n(),
        exemplos = if (individual) {
          lista_jogos(equipe_maior, equipe_menor, first(gols_maior), first(gols_menor))
        } else "",
        .groups = "drop"
      ) %>%
      mutate(pct = jogos / sum(jogos), empate = gols_maior == gols_menor)
  })

  grafico_placares <- reactive({
    d <- placares_visiveis()
    req(nrow(d) > 0)
    fin <- placar_da_final(ano_consultado())
    max_maior <- max(d$gols_maior)
    max_menor <- max(d$gols_menor)

    d <- d %>%
      mutate(
        tamanho = pmax(6, 35 * sqrt(jogos / max(jogos))),
        cor = ifelse(empate, "#ACB8C2", "#507591"),
        rotulo = ifelse(jogos / max(jogos) >= 0.57, paste0(pct_texto(pct), "%"), ""),
        hover = paste0(
          "<b>", gols_maior, " × ", gols_menor, "</b><br>",
          jogos, ifelse(jogos == 1, " jogo", " jogos"), " (", pct_texto(pct), "%)",
          ifelse(exemplos != "", paste0("<br><br>", exemplos), "")
        )
      )

    p <- plotly::plot_ly(
      x = d$gols_maior, y = d$gols_menor,
      type = "scatter", mode = "markers+text",
      marker = list(size = d$tamanho, color = d$cor, opacity = 0.85,
                    line = list(color = "#FFFFFF", width = 1)),
      text = d$rotulo, textposition = "top right",
      textfont = list(color = "#293B4B", size = 11),
      hovertext = d$hover, hoverinfo = "text", showlegend = FALSE
    )

    # Contorno verde no placar da final
    if (nrow(fin)) {
      tam_fin <- d$tamanho[d$gols_maior == fin$gols_maior[1] & d$gols_menor == fin$gols_menor[1]]
      p <- plotly::add_trace(
        p, x = fin$gols_maior[1], y = fin$gols_menor[1],
        type = "scatter", mode = "markers", inherit = FALSE,
        marker = list(size = max(c(tam_fin, 10)) + 8, color = "rgba(0,0,0,0)",
                      line = list(color = "#087D71", width = 3)),
        hoverinfo = "skip", showlegend = FALSE
      )
    }

    p %>%
      plotly::layout(
        font = list(family = "Lato"),
        xaxis = list(title = "Gols da equipe com maior placar", range = c(-0.7, max_maior + 0.9),
                     dtick = 1, zeroline = FALSE, gridcolor = "#ECF0F1"),
        yaxis = list(title = "Gols da equipe com menor placar", range = c(-0.7, max_menor + 0.7),
                     dtick = 1, zeroline = FALSE, gridcolor = "#ECF0F1"),
        shapes = list(list(type = "line", x0 = 0, y0 = 0, x1 = max_menor, y1 = max_menor,
                           layer = "below",
                           line = list(color = "#ACB8C2", dash = "dot", width = 1))),
        margin = list(l = 58, r = 20, t = 16, b = 55)
      ) %>%
      plotly::config(displaylogo = FALSE,
                     modeBarButtonsToRemove = c("lasso2d", "select2d"))
  })

  output$grafico_placares <- plotly::renderPlotly(grafico_placares())

  output$resumo_placares <- renderUI({
    d <- placares_visiveis()
    req(nrow(d) > 0)
    ano <- ano_consultado()
    individual <- identical(input$modo_media_gols, "individual")
    top <- d %>% filter(jogos == max(jogos))
    fin <- placar_da_final(ano)
    periodo <- if (individual) paste("Copa de", ano) else {
      paste("Copas de", min(edicoes_exibidas()), "a", ano)
    }

    texto_final <- if (nrow(fin)) {
      label <- if (ano == 1950L) "Decisão do quadrangular" else "Final"
      placar <- paste(traduzir_selecao(fin$equipe_maior), fin$gols_maior, "×",
                      fin$gols_menor, traduzir_selecao(fin$equipe_menor))
      detalhe <- traduzir_condicao_vitoria(fin$win_conditions)
      penaltis <- grepl("venceu nos pênaltis", detalhe, fixed = TRUE)
      if (penaltis) {
        placar <- paste(placar, "em campo")
        detalhe <- sub(
          "venceu nos pênaltis \\(([0-9]+) *- *([0-9]+)\\)$",
          "venceu por \\1 × \\2 nos pênaltis", detalhe
        )
      }
      span(paste0(label, ": ", placar, if (nzchar(detalhe)) paste0(" · ", detalhe)))
    }

    rotulo_top <- if (nrow(top) > 1L) "Mais comuns: " else "Mais comum: "
    placares_top <- paste(top$gols_maior, "×", top$gols_menor, collapse = ", ")
    div(
      class = "border rounded bg-white text-dark text-center fw-bold mx-auto px-3 py-2 mt-2",
      style = "width: fit-content; max-width: 100%;",
      div(class = "mb-1", periodo),
      div(
        class = "d-flex flex-wrap justify-content-center column-gap-3 row-gap-1",
        span(paste0(rotulo_top, placares_top, " (", pct_texto(top$pct[1]), "%)")),
        span(paste(nrow(d), "placares diferentes")),
        texto_final
      )
    )
  })

  invisible(list(dados = placares_visiveis, grafico = grafico_placares))
}
