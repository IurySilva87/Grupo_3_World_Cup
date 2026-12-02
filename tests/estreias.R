app_env <- new.env()
app <- source("app.R", local = app_env, encoding = "UTF-8")$value
stopifnot(inherits(app, "shiny.appobj"))
wc <- app_env$dados$worldcups
partidas <- app_env$dados$wcmatches
d <- app_env$resumir_estreias_copas(wc, partidas)
stopifnot(nrow(d) == 85L, !anyDuplicated(d$selecao), !anyNA(d$fase_estreia),
          sum(d$year == 1930L) == 13L,
          d$year[d$selecao == "Soviet Union"] == 1958L,
          d$year[d$selecao == "Russia"] == 1994L,
          sum(d$fase_estreia == "Campeã") == 3L,
          subset(d, selecao == "East Germany")$fase_estreia == "Segunda fase de grupos")
copas <- bind_rows(transmute(partidas, year, selecao = home_team),
                   transmute(partidas, year, selecao = away_team)) |>
  distinct(year, selecao) |>
  count(year)
stopifnot(identical(copas$n, wc$teams))
em_2018 <- subset(d, year == 2018L)
stopifnot(identical(em_2018$selecao_pt, c("Islândia", "Panamá")),
          all(em_2018$fase_estreia == "Fase de grupos"), all(em_2018$jogos == 3L),
          identical(em_2018$gols_marcados, c(2L, 2L)), identical(em_2018$gols_sofridos, c(5L, 11L)))

ui <- as.character(app_env$estreias_copas_ui("teste", wc$year))
stopifnot(grepl(paste0('data-values="', paste(wc$year, collapse = ","), '"'), ui, fixed = TRUE),
          grepl('data-type="double"', ui, fixed = TRUE),
          grepl('data-prettify-separator=""', ui, fixed = TRUE),
          regexpr('id="teste-periodo"', ui, fixed = TRUE)[1] >
            regexpr('id="teste-painel_grafico"', ui, fixed = TRUE)[1])

shiny::testServer(app_env$estreias_copas_server, args = list(wc_df = wc, m_df = partidas), {
  session$setInputs(periodo = c(0, 20), edicao = "TODAS", fase = "TODAS")
  stopifnot(output$total_estreantes == "85", nrow(dados_tabela()) == 85L,
            nrow(resumo_grafico()) == 21L, !is.null(output$painel_grafico))
  g <- plotly::plotly_build(grafico_estreias())$x
  series <- setNames(g$data, vapply(g$data, function(serie) serie$name, character(1)))
  total <- series[["Total de seleções"]]
  estreantes <- series[["Estreantes no recorte"]]
  stopifnot(length(series) == 2L, length(total$y) == length(wc$teams),
            all(as.numeric(total$y[match(wc$year, total$x)]) == wc$teams),
            estreantes$text[match("2018", estreantes$x)] == "6,25%",
            estreantes$text[match("1930", estreantes$x)] == "100%",
            estreantes$marker$color == "#D6A125", estreantes$textfont$color == "#000000",
            any(vapply(g$layout$annotations, function(a) a$text == "Número de seleções", logical(1))),
            !is.null(output$grafico))

  session$setInputs(edicao = "2002")
  stopifnot(nrow(dados_tabela()) == 4L, all(dados_tabela()$year == 2002L),
            grepl("copas-bandeiras/retangulares/kr.png", output$sede$html, fixed = TRUE),
            grepl("copas-bandeiras/retangulares/jp.png", output$sede$html, fixed = TRUE),
            nrow(resumo_grafico()) == 21L, output$total_estreantes == "85")
  session$setInputs(fase = "Campeã")
  stopifnot(output$total_estreantes == "3", identical(resumo_grafico()$teams, wc$teams),
            nrow(dados_tabela()) == 0L,
            grepl("Nenhuma estreia", output$tabela$html, fixed = TRUE))

  session$setInputs(periodo = c(19, 20), fase = "TODAS")
  stopifnot(is.na(ano_escolhido()), identical(copas_periodo()$year, c(2014L, 2018L)),
            output$total_estreantes == "3")
  session$setInputs(periodo = c(20, 20))
  stopifnot(output$total_estreantes == "2", nrow(resumo_grafico()) == 1L,
            resumo_grafico()$teams == 32L, resumo_grafico()$percentual == 2/32)
  session$setInputs(edicao = "2018")
  stopifnot(grepl("Rússia", output$sede$html, fixed = TRUE),
            grepl("copas-bandeiras/retangulares/is.png", output$tabela$html, fixed = TRUE))
  session$setInputs(periodo = c(0, 20), edicao = "TODAS")
  do.call(session$rootScope()$setInputs, setNames(list('[{"x":"2018"}]'), paste0("plotly_click-", fonte_grafico)))
  stopifnot(identical(ano_escolhido(), 2018L), nrow(dados_tabela()) == 2L)
  do.call(session$rootScope()$setInputs, setNames(list('[{"x":"2018"}]'), paste0("plotly_click-", fonte_grafico)))
  stopifnot(is.na(ano_escolhido()), nrow(dados_tabela()) == 85L)
})
cat("Estreias, 21 totais, filtros, bandeiras, barras e percentuais verificados.\n")
