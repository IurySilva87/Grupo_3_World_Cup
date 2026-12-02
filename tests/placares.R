# Execute com Rscript tests/placares.R a partir da raiz do projeto.
app_env <- new.env()
app <- source("app.R", local = app_env, encoding = "UTF-8")$value
stopifnot(inherits(app, "shiny.appobj"))

wc <- app_env$dados$worldcups
partidas <- app_env$dados$wcmatches

ui <- as.character(app_env$gols_copas_ui("teste", partidas))
controle <- regexpr('id="teste-deslizar_media_gols"', ui, fixed = TRUE)[1]
stopifnot(controle > regexpr('id="teste-grafico_placares"', ui, fixed = TRUE)[1],
          controle > regexpr('id="teste-grafico_media_gols"', ui, fixed = TRUE)[1],
          controle < regexpr('id="teste-tabela_gols_selecoes"', ui, fixed = TRUE)[1],
          grepl("Exibição dos dois gráficos", ui, fixed = TRUE))

shiny::testServer(app_env$gols_copas_server, args = list(wc_df = wc, m_df = partidas), {
  for (ano in wc$year) {
    for (modo in c("individual", "progressivo")) {
      session$setInputs(edicao_media_gols = ano, modo_media_gols = modo, edicao_gols = "2018")
      resumo <- placares$dados()
      d <- partidas[partidas$year %in% edicoes_exibidas(), ]
      fig <- plotly::plotly_build(placares$grafico())
      stopifnot(sum(resumo$jogos) == nrow(d),
                isTRUE(all.equal(sum(resumo$pct), 1)),
                sum((resumo$gols_maior + resumo$gols_menor) * resumo$jogos) ==
                  sum(d$home_score + d$away_score),
                all(resumo$gols_maior >= resumo$gols_menor),
                any(nzchar(resumo$exemplos)) == identical(modo, "individual"),
                length(fig$x$data) == 2L,
                any(resumo$gols_maior == fig$x$data[[2]]$x[1] &
                      resumo$gols_menor == fig$x$data[[2]]$y[1]))
    }
  }

  session$setInputs(edicao_media_gols = 2018L, modo_media_gols = "progressivo")
  stopifnot(nrow(placares$dados()) == 32L,
            grepl("1 × 0 (19,1%)", output$resumo_placares$html, fixed = TRUE),
            !is.null(output$grafico_placares), !is.null(output$grafico_media_gols))
  session$setInputs(modo_media_gols = "individual")
  stopifnot(grepl("1 × 0 (23,4%)", output$resumo_placares$html, fixed = TRUE))

  session$setInputs(edicao_media_gols = 1994L)
  html <- output$resumo_placares$html
  stopifnot(grepl("1 × 0, 2 × 1 (19,2%)", html, fixed = TRUE),
            grepl("Brasil 0 × 0 Itália em campo · Brasil venceu por 3 × 2 nos pênaltis", html, fixed = TRUE),
            grepl("Copa de 1994", output$resumo_media_gols$html, fixed = TRUE),
            output$kpi_total_gols_copa == "169",
            grepl("França", output$tabela_gols_selecoes, fixed = TRUE))
  session$setInputs(edicao_gols = "1994")
  stopifnot(output$kpi_total_gols_copa == "141",
            grepl("Estados Unidos", output$bandeiras_gols_ui$html, fixed = TRUE))

  session$setInputs(edicao_media_gols = 1950L)
  stopifnot(grepl("Decisão do quadrangular: Uruguai 2 × 1 Brasil",
                  output$resumo_placares$html, fixed = TRUE))
})
cat("Placares, dois modos, 21 Copas, exemplos, finais e independência dos filtros verificados.\n")
