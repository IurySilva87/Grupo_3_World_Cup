app_env <- new.env()
app <- source("app.R", local = app_env, encoding = "UTF-8")$value
stopifnot(inherits(app, "shiny.appobj"))
p <- app_env$dados$wcmatches
preparadas <- app_env$preparar_partidas(p, TRUE, app_env$traduzir_selecao, app_env$traduzir_fase)
stopifnot(nrow(preparadas) == 900L,
          !any(preparadas$home_team == preparadas$away_team),
          sum(preparadas$penaltis) == 30L,
          all(preparadas$winning_team[preparadas$penaltis] == preparadas$home_team[preparadas$penaltis] |
              preparadas$winning_team[preparadas$penaltis] == preparadas$away_team[preparadas$penaltis]))
alemanhas <- subset(preparadas, year == 1974 & home_team == "Alemanha" & away_team == "Alemanha Oriental")
stopifnot(nrow(alemanhas) == 1L, alemanhas$home_score == 0, alemanhas$away_score == 1)
longos <- app_env$confrontos_longos(preparadas)
longos_sem <- app_env$confrontos_longos(preparadas, penaltis_decidem = FALSE)
stopifnot(nrow(longos) == 1800L, sum(longos$resultado != longos_sem$resultado) == 60L)
pares <- app_env$resumir_pares(longos)
stopifnot(all(pares$J == pares$V + pares$E + pares$D))
reciprocos <- dplyr::inner_join(pares, pares, by = c("team" = "adversario", "adversario" = "team"))
stopifnot(nrow(reciprocos) == nrow(pares), all(reciprocos$J.x == reciprocos$J.y),
          all(reciprocos$GP.x == reciprocos$GC.y), all(reciprocos$V.x == reciprocos$D.y))
print(subset(pares, team == "Brasil") |> dplyr::summarise(J=sum(J), V=sum(V), E=sum(E), D=sum(D), adversarios=dplyr::n()))
print(subset(pares, team == "Brasil" & adversario == "Itália")[c("J","V","E","D","GP","GC","primeiro","ultimo")])
print(alemanhas[c("year","home_team","away_team","home_score","away_score")])
cat("Alguns nomes resultantes:", paste(intersect(c("Alemanha", "Alemanha Oriental", "Rússia", "União Soviética", "Sérvia", "Iugoslávia", "República Tcheca", "Tchecoslováquia"), unique(longos$team)), collapse=", "), "\n")

shiny::testServer(app_env$rivaisServer, args = list(partidas = p, traduzir = app_env$traduzir_selecao,
                                                   trad_fase = app_env$traduzir_fase), expr = {
  session$setInputs(time = "Brasil", anos = c(1930, 2018), min_jogos = 2L,
                    criterio = "saldo_v", min_rede = 1L)
  stopifnot(sum(do_time_todos()$J) == 109L, nrow(arestas()) == nrow(do_time_todos()),
            grepl("maior freguês", output$kpis$html, fixed = TRUE),
            !is.null(output$g_retrospecto),
            !is.null(output$t_retrospecto), !is.null(output$rede), !is.null(output$t_rede))
  for (crit in c("aprov", "saldo_gols")) {
    session$setInputs(criterio = crit)
    stopifnot(identical(do_time_todos()$valor, do_time_todos()[[crit]]), !is.null(output$g_retrospecto))
  }
  session$setInputs(time = "Áustria", anos = c(1930, 2018), min_jogos = 2L, criterio = "saldo_gols")
  for (crit in c("saldo_gols", "saldo_v", "aprov")) {
    session$setInputs(criterio = crit)
    built <- plotly::plotly_build(grafico_retrospecto())$x
    d <- dplyr::arrange(do_time(), dplyr::desc(valor), dplyr::desc(saldo_gols))
    adversarios <- unlist(lapply(built$data, function(trace) trace$y), use.names = FALSE)
    valores <- unlist(lapply(built$data, function(trace) trace$x), use.names = FALSE)
    stopifnot(length(adversarios) == nrow(d), setequal(adversarios, d$adversario),
              all(valores == d$valor[match(adversarios, d$adversario)]),
              all(vapply(built$data, function(trace) {
                trace$type == "bar" && trace$marker$color == app_env$CORES_STATUS[[trace$name]] &&
                  all(grepl("Áustria × ", trace$text, fixed = TRUE))
              }, logical(1))),
              identical(built$layout$yaxis$categoryarray, rev(d$adversario)),
              built$layout$shapes[[1]]$x0 == (if (crit == "aprov") 50 else 0),
              !is.null(output$g_retrospecto), !is.null(output$t_retrospecto))
  }

  session$setInputs(time = "Alemanha Oriental", anos = c(1974, 1974), min_jogos = 1L)
  stopifnot(nrow(arestas()) == 6L, any(arestas()$adversario == "Alemanha"), !is.null(output$rede))
  session$setInputs(time = "Islândia", anos = c(2018, 2018), min_jogos = 2L, min_rede = 1L)
  stopifnot(nrow(arestas()) == 3L, sum(do_time_todos()$J) == 3, !is.null(output$rede), !is.null(output$t_rede))
  kpis <- output$kpis$html
  stopifnot(grepl("adversário mais frequente (1 jogo)", kpis, fixed = TRUE),
            grepl("aproveitamento em 3 jogos contra 3 adversários", kpis, fixed = TRUE),
            grepl("maior freguês", kpis, fixed = TRUE), grepl("maior carrasco", kpis, fixed = TRUE),
            lengths(regmatches(kpis, gregexpr('class="valor">nenhum<', kpis, fixed = TRUE))) == 2L)
  erro <- tryCatch(do_time(), error = identity)
  stopifnot(inherits(erro, "error"), grepl("Nenhum adversário", conditionMessage(erro)))
})
partida_penaltis <- preparadas[which(preparadas$penaltis)[1], ]
for (vencedor in c(NA_character_, "", "Seleção fora do confronto")) {
  partida_incompleta <- transform(partida_penaltis, winning_team = vencedor)
  stopifnot(identical(app_env$confrontos_longos(partida_incompleta)$resultado, rep("Empate", 2L)))
}
stopifnot(identical(sort(app_env$confrontos_longos(partida_penaltis)$resultado), c("Derrota", "Vitória")))
cat("Verificações de Carrasco e freguês concluídas.\n")
