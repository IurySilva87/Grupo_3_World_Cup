env <- new.env()
stopifnot(inherits(source("app.R", local = env, encoding = "UTF-8")$value, "shiny.appobj"))
p <- env$preparar_partidas(env$dados$wcmatches, TRUE, env$traduzir_selecao, env$traduzir_fase)
stopifnot(nrow(p) == 900L, !anyNA(p$date))
elo <- env$calcular_elo(p)
glicko <- env$calcular_glicko2(p)
for (calc in list(elo, glicko)) {
  stopifnot(nrow(calc) == 900L, all(is.finite(calc$elo_casa)), all(is.finite(calc$elo_fora)),
            all(is.finite(calc$esp_casa)), all(calc$esp_casa > 0 & calc$esp_casa < 1))
  fim <- env$elo_fim_de_copa(calc)
  stopifnot(!anyDuplicated(fim[c("team","year")]), nrow(fim) == sum(env$dados$worldcups$teams))
  print(head(fim |> dplyr::filter(year == 2018L) |> dplyr::arrange(desc(elo)), 4))
}
stopifnot(all(glicko$rd_casa > 0 & glicko$rd_casa <= 350),
          all(glicko$rd_fora > 0 & glicko$rd_fora <= 350))
v <- env$glicko2_atualizar(mu = 0, phi = 200/env$G2_ESCALA, sigma = .06,
        dif = (1500-c(1400,1550,1700))/env$G2_ESCALA,
        phi_adv = c(30,100,300)/env$G2_ESCALA, s=c(1,0,0), tau=.5)
ref <- c(1500+env$G2_ESCALA*v$mu, env$G2_ESCALA*v$phi, v$sigma)
print(ref)
stopifnot(abs(ref[1]-1464.06)<.03, abs(ref[2]-151.52)<.03, abs(ref[3]-.05999)<.00001)

# Exemplo Elo: mando neutro, 1–0, K=40, 1500 de cada lado.
jogo <- p[1, ]
jogo$home_score <- 1
jogo$away_score <- 0
e <- env$calcular_elo(jogo, k=40, bonus_sede=0)
stopifnot(e$elo_casa == 1520, e$elo_fora == 1480, e$esp_casa == .5)
jogo$home_score <- jogo$away_score <- 0
stopifnot(env$calcular_elo(jogo, bonus_sede=0)$elo_casa == 1500)

# A interface oferece os extremos dos parâmetros.
for (tau in c(.3,1.2)) for (bonus in c(0,200)) {
  stopifnot(all(is.finite(env$calcular_glicko2(p, tau=tau, bonus_sede=bonus)$elo_casa)))
}
for (k in c(10,60)) for (bonus in c(0,200)) for (margem in c(FALSE,TRUE)) {
  stopifnot(all(is.finite(env$calcular_elo(p, k=k, bonus_sede=bonus, usar_margem=margem)$elo_casa)))
}
shiny::testServer(env$eloServer, args=list(partidas=env$dados$wcmatches, traduzir=env$traduzir_selecao,
                                         trad_fase=env$traduzir_fase), expr={
  session$setInputs(sistema="elo", k=40, bonus=100, margem=TRUE, tau=0.5,
                    times=c("Brasil","Alemanha","Itália","Argentina","França"), n_zebras=12L,
                    time_a="Brasil", ano_a="1970", time_b="Espanha", ano_b="2010", jogar=0L)
  for (sistema in c("elo","glicko")) {
    session$setInputs(sistema=sistema)
    d <- duelo()
    stopifnot(nrow(zebras())==12L, abs(sum(c(d$p_a,d$p_e,d$p_b))-1)<1e-10)
    alvo <- if (sistema == "elo") c(.4439699,.2657351,.2902950) else c(.4881474,.2598151,.2520376)
    stopifnot(all(abs(c(d$p_a,d$p_e,d$p_b)-alvo)<1e-6))
    calibracao <- unname(coef(lm(I(home_score - away_score) ~ 0 + dif_elo, data = elo())))
    stopifnot(identical(d$beta, calibracao))
    trajetorias <- plotly::plotly_build(grafico_trajetoria())$x$data
    stopifnot(setequal(vapply(trajetorias, function(serie) serie$name, ""), input$times))
    for (serie in trajetorias) {
      esperado <- dplyr::arrange(dplyr::filter(copa(), team == serie$name), year)
      stopifnot(all(serie$x == esperado$year), all(serie$y == esperado$elo),
                all(grepl("RD:", serie$text, fixed = TRUE) == (sistema == "glicko")))
    }
    barras <- plotly::plotly_build(grafico_zebras())$x$data
    stopifnot(sum(lengths(lapply(barras, function(serie) serie$x))) == 12L)
    for (serie in barras) {
      esperado <- dplyr::filter(zebras(), fase == serie$name)
      stopifnot(all(serie$y == esperado$jogo), all(serie$x == 100 * esperado$prob_vencedor))
    }

    for (adversario in c("Espanha", "Brasil")) {
      if (adversario == "Brasil") {
        session$setInputs(time_a = "França", ano_a = "2018", time_b = "Brasil", ano_b = "1958")
      }
      grade <- dplyr::filter(duelo()$grade, ga <= 6, gb <= 6)
      mapa <- plotly::plotly_build(grafico_placares())$x$data[[1]]
      stopifnot(mapa$type == "heatmap", identical(dim(mapa$z), c(7L, 7L)),
                all(mapa$z[cbind(grade$gb + 1L, grade$ga + 1L)] == 100 * grade$prob),
                grepl(duelo()$a, mapa$hovertext[1, 1], fixed = TRUE))
    }
    session$setInputs(time_a = "Brasil", ano_a = "1970", time_b = "Espanha", ano_b = "2010")
    ranking <- ranking_historico()
    stopifnot(all(c("Rating na última Copa", "Última Copa") %in% names(ranking)),
              ranking[ranking$`Seleção` == "Alemanha Oriental", "Última Copa"][[1]] == 1974,
              ("RD na última Copa" %in% names(ranking)) == (sistema == "glicko"))
    for (name in c("kpis","g_trajetoria","t_ranking","g_zebras","t_zebras",
                   "kpis_duelo","g_placares","txt_duelo","t_placares")) {
      stopifnot(!is.null(output[[name]]))
    }
    stopifnot(grepl("pontuação esperada", output$kpis$html, fixed = TRUE),
              grepl("Pontuação esperada antes do jogo", jsonlite::toJSON(output$g_zebras), fixed = TRUE),
              grepl("Pontuação esperada do vencedor", jsonlite::toJSON(output$t_zebras), fixed = TRUE))
  }
  aviso <- "Clique em Jogar! para sortear um placar"
  stopifnot(is.null(sorteio()), grepl(aviso, output$placar$html, fixed = TRUE))
  session$setInputs(jogar=1L)
  stopifnot(grepl("Espanha 2010", sorteio(), fixed = TRUE))
  session$setInputs(time_b="França", ano_b="1998")
  stopifnot(is.null(sorteio()), grepl(aviso, output$placar$html, fixed = TRUE))
  session$setInputs(time_b="Espanha", ano_b="2010")
  stopifnot(is.null(sorteio()))
  session$setInputs(jogar=2L)
  session$setInputs(tau=.6)
  stopifnot(is.null(sorteio()))
  session$setInputs(jogar=3L)
  session$setInputs(bonus=125)
  stopifnot(is.null(sorteio()))
  session$setInputs(jogar=4L)
  session$setInputs(sistema="elo")
  stopifnot(is.null(sorteio()))
  session$setInputs(jogar=5L)
  session$setInputs(k=45)
  stopifnot(is.null(sorteio()))
  session$setInputs(jogar=6L)
  session$setInputs(margem=FALSE)
  stopifnot(is.null(sorteio()))
  session$setInputs(jogar=7L)
  session$setInputs(ano_a="1962")
  stopifnot(is.null(sorteio()))
  session$setInputs(jogar=8L)
  stopifnot(grepl("Brasil 1962", sorteio(), fixed = TRUE))
})
cat("Verificações de Ranking Elo e Glicko-2 concluídas.\n")
