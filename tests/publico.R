# Execute com Rscript tests/publico.R na raiz do projeto.
app_env <- new.env()
app <- source("app.R", local = app_env, encoding = "UTF-8")$value
stopifnot(inherits(app, "shiny.appobj"))
wc <- app_env$dados$worldcups
anos <- sort(wc$year)

ui <- as.character(app_env$ui)
menu <- regmatches(ui, regexpr("(?s)<nav class=\"navbar [^>]*>.*?</nav>", ui, perl = TRUE))
stopifnot(length(regmatches(menu, gregexpr('data-bs-toggle="tab"', menu, fixed = TRUE))[[1]]) == 10L,
          grepl("Público nas Copas", menu, fixed = TRUE))

aba <- as.character(app_env$publico_copas_ui("teste", wc))
pos <- function(id) regexpr(paste0('id="teste-', id, '"'), aba, fixed = TRUE)[1]
stopifnot(pos("barra") > pos("grafico_total"), pos("barra") > pos("grafico_media"),
          pos("tabela") > pos("barra"), pos("bandeiras") > pos("edicao"),
          grepl(paste0('data-values="', paste(anos, collapse = ","), '"'), aba, fixed = TRUE))

shiny::testServer(app_env$publico_copas_server, args = list(wc_df = wc), {
  session$setInputs(edicao = "2018", barra = 20, modo = "acumulado")
  stopifnot(output$total == "40.532.478", output$media == "45.036",
            output$jogos == "Calculado sobre 900 jogos", output$edicoes == "21 edições",
            output$maior == "3.587.538", grepl("1994", output$sede_maior, fixed = TRUE),
            nrow(dados_recorte()) == 21L,
            !is.null(output$grafico_total), !is.null(output$grafico_media))
  session$setInputs(barra = match(1994L, anos) - 1L)
  stopifnot(ano_em_foco() == 1994L, nrow(dados_recorte()) == 15L,
            output$total == "22.042.245", output$media == "42.718",
            resumo()$jogos == 516L, grepl("us.png", output$bandeiras$html, fixed = TRUE),
            grepl('aria-current="true"', output$tabela$html, fixed = TRUE),
            !grepl("<td>2018</td>", output$tabela$html, fixed = TRUE))
  session$setInputs(modo = "individual")
  total <- plotly::plotly_build(grafico("attendance"))$x$data[[1]]
  media <- plotly::plotly_build(grafico("media"))$x$data[[1]]
  stopifnot(output$total == "3.587.538", output$media == "68.991",
            nrow(dados_recorte()) == 1L, total$x == 1994L, media$x == 1994L,
            total$marker$color == "#D5A326", media$marker$color == "#D5A326",
            media$mode == "lines+markers+text",
            grepl("<td>1994</td>", output$tabela$html, fixed = TRUE),
            !grepl("<td>1990</td>", output$tabela$html, fixed = TRUE))

  session$setInputs(edicao = "2002")
  stopifnot(ano_em_foco() == 2002L, output$total == "2.705.197",
            grepl("kr.png", output$bandeiras$html, fixed = TRUE),
            grepl("jp.png", output$bandeiras$html, fixed = TRUE))
  session$setInputs(modo = "acumulado")
  stopifnot(nrow(dados_recorte()) == 17L, max(dados_recorte()$year) == 2002L,
            grepl("17 edições no recorte", output$recorte_tabela, fixed = TRUE))
  session$setInputs(barra = 0)
  stopifnot(ano_em_foco() == 1930L, output$edicoes == "1 edição",
            grepl("uy.png", output$bandeiras$html, fixed = TRUE),
            length(plotly::plotly_build(grafico("media"))$x$data[[1]]$y) == 1)
})
cat("Dez abas, dados de público, dois modos, gráficos, filtros e bandeiras verificados.\n")
