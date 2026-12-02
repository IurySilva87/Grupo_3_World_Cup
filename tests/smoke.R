# Execute a partir da raiz: Rscript tests/smoke.R
app_env <- new.env()
app <- source("app.R", local = app_env, encoding = "UTF-8")$value
stopifnot(inherits(app, "shiny.appobj"))

dados <- app_env$dados
wc <- dados$worldcups
partidas <- dados$wcmatches
originais <- tools::md5sum(file.path("data", "raw", app_env$fontes_copas))
for (nome in names(dados)) {
  referencia <- utils::read.csv(file.path("data", "conferencia", paste0(nome, "_corrigido.csv")),
                                stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  stopifnot(identical(dados[[nome]], referencia))
}
stopifnot(nrow(wc) == 21L, nrow(partidas) == 900L,
          sum(partidas$home_score + partidas$away_score) == 2548L,
          sum(wc$attendance) == 40532478L)

shiny::testServer(app_env$gols_copas_server, args = list(wc_df = wc, m_df = partidas), {
  stopifnot(ano_consultado() == 2018L, length(edicoes_exibidas()) == 21L)

  session$setInputs(edicao_media_gols = 1954L, modo_media_gols = "progressivo", edicao_gols = "2018")
  df <- classificacao_edicao_gols()
  stopifnot(identical(df$colocacao, c(paste0(1:4, "º"), rep("5º–8º", 4L),
                                     rep("9º–16º", 8L), rep("17º–32º", 16L))),
            df$colocacao[df$selecao == "Iran"] == "17º–32º",
            all(df$colocacao[df$selecao %in% c("Argentina", "Japan")] == "9º–16º"),
            output$kpi_total_gols_copa == "169", output$kpi_media_gols_jogo == "2,64",
            grepl("Rússia", output$bandeiras_gols_ui$html, fixed = TRUE),
            grepl("Copa de 1954", output$resumo_media_gols$html, fixed = TRUE),
            grepl("Média: 5,38", output$resumo_media_gols$html, fixed = TRUE),
            grepl("Colocação ou faixa", output$tabela_gols_selecoes, fixed = TRUE),
            !is.null(output$grafico_media_gols))

  session$setInputs(hover_media_gols = list(
    x = 1954, y = 5, coords_css = list(x = 300, y = 90),
    img_css_ratio = list(x = 2, y = 2),
    range = list(left = 100, right = 700, top = 40, bottom = 580),
    domain = list(left = 1930, right = 2018)
  ))
  stopifnot(grepl("Copa de 1954", output$detalhes_hover_media_gols$html, fixed = TRUE),
            grepl("140", output$detalhes_hover_media_gols$html, fixed = TRUE),
            grepl("height: 270.0px", output$detalhes_hover_media_gols$html, fixed = TRUE))
  session$setInputs(hover_media_gols = list(x = 2018, y = 2, coords_css = list(x = 300, y = 90)))
  stopifnot(inherits(tryCatch(edicao_em_foco(), error = identity), "shiny.silent.error"))

  session$setInputs(edicao_media_gols = 2014L, modo_media_gols = "individual")
  stopifnot(identical(edicoes_exibidas(), 2014L),
            grepl("Média: 2,67", output$resumo_media_gols$html, fixed = TRUE),
            !is.null(output$grafico_media_gols), output$kpi_total_gols_copa == "169")
  session$setInputs(hover_media_gols = list(x = 2014, y = 3, coords_css = list(x = 300, y = 90)))
  stopifnot(grepl("Copa de 2014", output$detalhes_hover_media_gols$html, fixed = TRUE))

  for (ano in wc$year) {
    session$setInputs(edicao_gols = as.character(ano))
    df <- classificacao_edicao_gols()
    stopifnot(nrow(df) == wc$teams[wc$year == ano], !anyDuplicated(df$selecao),
              identical(df$colocacao[1:4], paste0(1:4, "º")),
              sum(df$gols_marcados) == wc$goals_scored[wc$year == ano],
              sum(df$saldo_gols) == 0)
    faixas <- switch(as.character(ano),
      "1930" = "5º–13º",
      "1950" = "5º–13º",
      "1974" = c("5º–8º", "9º–16º"),
      "1978" = c("5º–8º", "9º–16º"),
      "1982" = c("5º–12º", "13º–24º"),
      NULL
    )
    if (!is.null(faixas)) stopifnot(identical(unique(df$colocacao[-(1:4)]), faixas))
  }
  for (ano in wc$year) {
    session$setInputs(edicao_gols = as.character(ano))
    html_bandeiras <- output$bandeiras_gols_ui$html
    sedes <- app_env$partes_pais_sede(wc$host[wc$year == ano])
    arquivos <- vapply(sedes, app_env$arquivo_bandeira_local, "")
    stopifnot(all(file.exists(file.path("www", "bandeiras", "retangulares", arquivos))),
              all(vapply(paste0("copas-bandeiras/retangulares/", arquivos), grepl, logical(1),
                         x = html_bandeiras, fixed = TRUE)),
              !grepl("https://", html_bandeiras, fixed = TRUE),
              grepl("width: 120px; max-width: 100%; height: auto;", html_bandeiras, fixed = TRUE))
  }
  session$setInputs(edicao_gols = "1982")
  stopifnot(grepl("Bandeira — Espanha", output$bandeiras_gols_ui$html, fixed = TRUE),
            grepl("copas-bandeiras/retangulares/es.png", output$bandeiras_gols_ui$html, fixed = TRUE))
  session$setInputs(edicao_gols = "2002")
  stopifnot(grepl("Japão", output$bandeiras_gols_ui$html, fixed = TRUE),
            grepl("Coreia do Sul", output$bandeiras_gols_ui$html, fixed = TRUE),
            lengths(regmatches(output$bandeiras_gols_ui$html,
                               gregexpr("<img ", output$bandeiras_gols_ui$html, fixed = TRUE))) == 2L)
})

shiny::testServer(app_env$sedes_jogos_server, args = list(wc_df = wc, m_df = partidas), {
  session$setInputs(edicao_sede = "2014", cidade_sede_filtro = "Porto Alegre")
  stopifnot(output$kpi_publico_edicao == "3.429.873",
            grepl("Austrália x Países Baixos", output$tabela_jogos_sede, fixed = TRUE),
            !is.null(output$mapa_sedes),
            !is.null(output$grafico_jogos_por_sede),
            nrow(jogos_por_sede()) == 12L, sum(jogos_por_sede()$jogos) == 64L)

  brasilia <- subset(jogos_por_sede(), city == "Brasília")
  session$setInputs(clique_jogos_por_sede = list(x = 2, y = brasilia$ordem))
  stopifnot(cidade_selecionada() == "Brasília", output$kpi_publico_cidade == "7",
            lengths(regmatches(output$tabela_jogos_sede, gregexpr("<tr>", output$tabela_jogos_sede, fixed = TRUE))) == 8L,
            nrow(jogos_por_sede()) == 12L)
  session$setInputs(cidade_sede_filtro = "Curitiba")
  stopifnot(cidade_selecionada() == "Curitiba", output$kpi_publico_cidade == "4")
  session$setInputs(edicao_sede = "2002")
  stopifnot(cidade_selecionada() == "TODAS", nrow(jogos_por_sede()) == 20L,
            !is.null(output$grafico_jogos_por_sede))

  for (ano in wc$year) {
    session$setInputs(edicao_sede = as.character(ano))
    host <- wc$host[wc$year == ano]
    html <- output$bandeiras_sede_ui$html
    sedes <- app_env$partes_pais_sede(host)
    arquivos <- vapply(sedes, app_env$arquivo_bandeira_local, "")
    stopifnot(all(vapply(paste0("copas-bandeiras/retangulares/", arquivos), grepl,
                         logical(1), x = html, fixed = TRUE)),
              grepl("height: auto;", html, fixed = TRUE),
              !grepl("https://", html, fixed = TRUE))
  }
  session$setInputs(edicao_sede = "1954")
  stopifnot(grepl("copas-bandeiras/retangulares/ch.png", output$bandeiras_sede_ui$html, fixed = TRUE))
  session$setInputs(edicao_sede = "2002")
  stopifnot(all(vapply(c("copas-bandeiras/retangulares/kr.png", "copas-bandeiras/retangulares/jp.png"),
                      grepl, logical(1), x = output$bandeiras_sede_ui$html, fixed = TRUE)))
  session$setInputs(edicao_sede = "NAO_SELECIONADO")
  stopifnot(grepl("Exibindo mapa-múndi histórico", output$bandeiras_sede_ui$html, fixed = TRUE),
            !grepl("<img", output$bandeiras_sede_ui$html, fixed = TRUE))
})

shiny::testServer(app_env$desempenho_selecao_server, args = list(wc_df = wc, m_df = partidas), {
  session$setInputs(selecao_escolhida = "Brazil")
  historico <- historico_edicoes()
  stopifnot(resumo_sel()[["Participações"]] == 21L,
            posicao_selecao_edicao("Russia", 2018L) == 7L,
            sum(historico$jogos) == 109L, sum(historico$gols_pro) == 229L,
            sum(historico$gols_contra) == 105L,
            historico$rotulo_pos[historico$ano == 2018L] == "6º*",
            output$total_partidas_box == "109", output$saldo_gols_box == "+124",
            grepl("Gols marcados", output$tabela_desempenho, fixed = TRUE),
            grepl("width: 120px; max-width: 100%; height: auto;", output$bandeira_selecao_ui$html, fixed = TRUE),
            grepl("21 participações", output$total_edicoes_tabela, fixed = TRUE),
            grepl("> 1930 <", output$tabela_desempenho, fixed = TRUE),
            lengths(regmatches(output$tabela_desempenho, gregexpr("<tr>", output$tabela_desempenho, fixed = TRUE))) == 22L)

  opcoes <- unique(c(partidas$home_team, partidas$away_team))
  flags <- vapply(opcoes, app_env$arquivo_bandeira_local, "")
  stopifnot(all(file.exists(file.path("www", "bandeiras", "retangulares", flags))),
            all(file.exists(file.path("www", "bandeiras", "circulares", flags))))

  exemplos <- list(
    Australia = c(1974L, 2006L, 2010L, 2014L, 2018L),
    "Soviet Union" = c(1958L, 1962L, 1966L, 1970L, 1982L, 1986L, 1990L),
    "East Germany" = 1974L,
    Brazil = as.integer(wc$year)
  )
  for (selecao in names(exemplos)) {
    session$setInputs(selecao_escolhida = selecao)
    path <- app_env$arquivo_bandeira_local(selecao)
    circulo <- obter_grob_bandeira(path, 30)
    stopifnot(identical(circulo$width, circulo$height),
              grDevices::col2rgb(circulo$raster[1, 1], alpha = TRUE)[4] == 0L,
              grDevices::col2rgb(circulo$raster[48, 48], alpha = TRUE)[4] == 255L,
              grepl(paste0("copas-bandeiras/retangulares/", path), output$bandeira_selecao_ui$html,
                    fixed = TRUE))
    grafico <- grafico_desempenho()
    eixos <- ggplot_build(grafico)$layout$panel_params[[1]]
    pontos <- Filter(function(camada) inherits(camada$geom, "GeomCustomAnn"), grafico$layers)
    stopifnot(identical(eixos$x$get_labels(), as.character(exemplos[[selecao]])),
              grafico$theme$axis.text.x$angle == 0,
              length(pontos) == length(exemplos[[selecao]]),
              !is.null(output$grafico_desempenho_edicoes))
  }
})

source("code/02_basic_stats.R", local = app_env, encoding = "UTF-8")
stopifnot(app_env$compute_basic_stats(save_results = FALSE)$resumo_edicoes$total_publico == 40532478L)

html <- as.character(app_env$gols_copas_ui("teste", partidas))
stopifnot(all(vapply(c('id="teste-deslizar_media_gols"', 'data-entrada="teste-edicao_media_gols"',
                      'data-rotulo="teste-ano_visivel_media_gols"',
                      'data-hover-id="teste-hover_media_gols"',
                      'id="teste-bandeiras_gols_ui"'),
                    grepl, logical(1), x = html, fixed = TRUE)),
          regexpr("Total de Gols da Copa", html, fixed = TRUE)[1] <
            regexpr("Evolução dos gols por jogo nas Copas", html, fixed = TRUE)[1],
          !grepl("Placar jogo a jogo", html, fixed = TRUE),
          !grepl("selecao_gols_filtro", html, fixed = TRUE))
html_sedes <- as.character(app_env$sedes_jogos_ui("teste"))
stopifnot(grepl('id="teste-grafico_jogos_por_sede"', html_sedes, fixed = TRUE),
          grepl('data-click-id="teste-clique_jogos_por_sede"', html_sedes, fixed = TRUE))
html_desempenho <- as.character(app_env$desempenho_selecao_ui("teste", partidas))
stopifnot(grepl('align-items: center; justify-content: center; text-align: center;', html_desempenho, fixed = TRUE),
          grepl('max-height: 214px; overflow: auto; scrollbar-gutter: stable;', html_desempenho, fixed = TRUE),
          grepl('position: sticky; top: 0;', html_desempenho, fixed = TRUE))
atalho <- source("code/arquivo_shiny.R", local = new.env(), chdir = TRUE, encoding = "UTF-8")$value
stopifnot(inherits(atalho, "shiny.appobj"),
          identical(originais, tools::md5sum(file.path("data", "raw", app_env$fontes_copas))))
cat("Verificações do app, dos módulos e das bases concluídas.\n")
