# =============================================================================
# aba_elo.R — Aba "Rankings (Elo e Glicko-2) e Máquina do Tempo"
#
# Ideia: as partidas da base (m_df) bastam para reconstruir um ranking de força
# de todas as seleções, de 1930 a 2018, por dois sistemas à escolha do usuário:
#   - Elo ........ nota atualizada jogo a jogo (Elo, 1978; World Football Elo Ratings)
#   - Glicko-2 ... nota, desvio (RD) e volatilidade atualizados a cada Copa (Glickman, 2012)
# Com o ranking dá para ver:
#   1. Trajetórias ......... ascensão e queda das seleções ao longo das Copas
#   2. Zebras .............. vitórias mais improváveis segundo a nota pré-jogo
#   3. Máquina do tempo .... confronto hipotético entre seleções de épocas
#                            diferentes (ex.: Brasil 1970 × Espanha 2010)
#
# Uso no app:
#   nav_panel("Ranking Elo e Glicko-2", eloUI("elo"))              # ui
#   eloServer("elo", m_df, traduzir_selecao, traduzir_fase)        # server
#
# Depende de code/aba_utils.R. Usa apenas a base de partidas (m_df).
# Pacotes adicionais: plotly e DT.
# =============================================================================

library(shiny)
library(bslib)
library(bsicons)
library(dplyr)
library(plotly)
library(DT)

# ---- Funções de análise -----------------------------------------------------

# Calcula o Elo jogo a jogo. Todas as seleções começam com 1500 pontos.
#   esperado = 1 / (1 + 10^(-dif/400))            dif = Elo casa - Elo fora (+ bônus da sede)
#   novo Elo = Elo + K * multiplicador * (resultado - esperado)
# resultado: 1 vitória, 0,5 empate (inclui decisão por pênaltis), 0 derrota.
# O multiplicador por margem de gols segue o World Football Elo Ratings
# (1 para até um gol, 1,5 para dois, (11 + gols)/8 para três ou mais).
calcular_elo <- function(partidas, k = 40, bonus_sede = 100, usar_margem = TRUE) {
  p <- arrange(partidas, date)
  times <- unique(c(p$home_team, p$away_team))
  elo <- setNames(rep(1500, length(times)), times)

  n <- nrow(p)
  dif_elo <- esp_casa <- elo_casa <- elo_fora <- numeric(n)

  for (i in seq_len(n)) {
    casa <- p$home_team[i]
    fora <- p$away_team[i]
    dif  <- (elo[[casa]] + bonus_sede * (casa == p$country[i])) -
            (elo[[fora]] + bonus_sede * (fora == p$country[i]))
    esperado  <- 1 / (1 + 10^(-dif / 400))
    saldo     <- p$home_score[i] - p$away_score[i]
    resultado <- (sign(saldo) + 1) / 2
    mult <- if (!usar_margem || abs(saldo) <= 1) 1
            else if (abs(saldo) == 2) 1.5
            else (11 + abs(saldo)) / 8
    delta <- k * mult * (resultado - esperado)

    elo[[casa]] <- elo[[casa]] + delta
    elo[[fora]] <- elo[[fora]] - delta

    dif_elo[i]  <- dif
    esp_casa[i] <- esperado
    elo_casa[i] <- elo[[casa]]
    elo_fora[i] <- elo[[fora]]
  }
  mutate(p, dif_elo = dif_elo, esp_casa = esp_casa, elo_casa = elo_casa, elo_fora = elo_fora,
         rd_casa = NA_real_, rd_fora = NA_real_)   # o Elo não tem medida de incerteza
}

# ---- Glicko-2 (Glickman, 2012) ----------------------------------------------

G2_ESCALA <- 173.7178   # conversão entre a escala Glicko (r, RD) e a interna (mu, phi)

# Peso do adversário conforme a incerteza dele: g(phi) = 1 / sqrt(1 + 3 phi^2 / pi^2)
g2_g <- function(phi) 1 / sqrt(1 + 3 * phi^2 / pi^2)

# Atualiza UMA seleção ao fim de um período de avaliação (passos 3 a 7 do artigo).
#   mu, phi, sigma .. nota, desvio e volatilidade no início do período (escala interna)
#   dif ............. mu próprio - mu do adversário em cada jogo (já com bônus de sede)
#   phi_adv ......... desvio de cada adversário
#   s ............... resultado de cada jogo (1; 0,5; 0)
#   tau ............. constante do sistema (limita a variação da volatilidade)
glicko2_atualizar <- function(mu, phi, sigma, dif, phi_adv, s, tau) {
  g     <- g2_g(phi_adv)
  E     <- 1 / (1 + exp(-g * dif))
  v     <- 1 / sum(g^2 * E * (1 - E))          # variância estimada da nota
  soma  <- sum(g * (s - E))
  delta <- v * soma                            # melhora estimada

  # Nova volatilidade: raiz de f(x) pelo algoritmo de Illinois
  a <- log(sigma^2)
  f <- function(x) {
    exp(x) * (delta^2 - phi^2 - v - exp(x)) / (2 * (phi^2 + v + exp(x))^2) - (x - a) / tau^2
  }
  A <- a
  if (delta^2 > phi^2 + v) {
    B <- log(delta^2 - phi^2 - v)
  } else {
    k <- 1
    while (f(a - k * tau) < 0) k <- k + 1
    B <- a - k * tau
  }
  fA <- f(A)
  fB <- f(B)
  while (abs(B - A) > 1e-6) {
    C  <- A + (A - B) * fA / (fB - fA)
    fC <- f(C)
    if (fC * fB <= 0) {
      A  <- B
      fA <- fB
    } else {
      fA <- fA / 2
    }
    B  <- C
    fB <- fC
  }
  sigma_novo <- exp(A / 2)

  phi_estrela <- sqrt(phi^2 + sigma_novo^2)
  phi_novo    <- 1 / sqrt(1 / phi_estrela^2 + 1 / v)
  list(mu = mu + phi_novo^2 * soma, phi = phi_novo, sigma = sigma_novo)
}

# Calcula o Glicko-2 de todas as seleções. Cada Copa é um período de avaliação:
# os jogos da edição são avaliados com as notas do início dela e todas as seleções
# são atualizadas de uma vez ao final. Início: r = 1500, RD = 350, sigma = 0,06.
# Quem fica fora de uma Copa (depois de estrear) tem apenas o RD aumentado.
# A probabilidade pré-jogo usa a incerteza das duas seleções:
#   E = 1 / (1 + exp(-g(sqrt(phi1^2 + phi2^2)) * (mu1 - mu2)))
# Devolve as mesmas colunas de calcular_elo(), mais o RD de cada seleção.
calcular_glicko2 <- function(partidas, tau = 0.5, bonus_sede = 100,
                             rd_inicial = 350, vol_inicial = 0.06) {
  p     <- arrange(partidas, date)
  times <- unique(c(p$home_team, p$away_team))
  phi0  <- rd_inicial / G2_ESCALA
  mu      <- setNames(rep(0, length(times)), times)
  phi     <- setNames(rep(phi0, length(times)), times)
  sigma   <- setNames(rep(vol_inicial, length(times)), times)
  estreou <- setNames(rep(FALSE, length(times)), times)

  n <- nrow(p)
  dif_elo <- esp_casa <- elo_casa <- elo_fora <- rd_casa <- rd_fora <- numeric(n)

  for (ano in sort(unique(p$year))) {
    idx  <- which(p$year == ano)
    casa <- p$home_team[idx]
    fora <- p$away_team[idx]
    sede <- p$country[idx]

    # Diferença de nota no início do período, com bônus para quem joga no próprio país
    dif <- unname((mu[casa] + (casa == sede) * bonus_sede / G2_ESCALA) -
                  (mu[fora] + (fora == sede) * bonus_sede / G2_ESCALA))
    s   <- (sign(p$home_score[idx] - p$away_score[idx]) + 1) / 2

    dif_elo[idx]  <- G2_ESCALA * dif
    esp_casa[idx] <- 1 / (1 + exp(-g2_g(sqrt(unname(phi[casa])^2 + unname(phi[fora])^2)) * dif))

    # Novos valores de quem jogou (todos calculados com os valores antigos)
    jogaram <- unique(c(casa, fora))
    novos <- lapply(jogaram, function(time) {
      em_casa   <- casa == time
      visitante <- fora == time
      glicko2_atualizar(
        mu[[time]], phi[[time]], sigma[[time]],
        dif     = c(dif[em_casa], -dif[visitante]),
        phi_adv = unname(c(phi[fora[em_casa]], phi[casa[visitante]])),
        s       = c(s[em_casa], 1 - s[visitante]),
        tau     = tau
      )
    })

    # Ausentes que já estrearam: só a incerteza cresce (limitada ao RD inicial)
    ausentes <- setdiff(times[estreou], jogaram)
    phi[ausentes] <- pmin(sqrt(phi[ausentes]^2 + sigma[ausentes]^2), phi0)

    for (j in seq_along(jogaram)) {
      mu[[jogaram[j]]]    <- novos[[j]]$mu
      phi[[jogaram[j]]]   <- novos[[j]]$phi
      sigma[[jogaram[j]]] <- novos[[j]]$sigma
    }
    estreou[jogaram] <- TRUE

    # Notas ao fim da Copa, repetidas em todos os jogos da edição
    elo_casa[idx] <- 1500 + G2_ESCALA * unname(mu[casa])
    elo_fora[idx] <- 1500 + G2_ESCALA * unname(mu[fora])
    rd_casa[idx]  <- G2_ESCALA * unname(phi[casa])
    rd_fora[idx]  <- G2_ESCALA * unname(phi[fora])
  }
  mutate(p, dif_elo = dif_elo, esp_casa = esp_casa, elo_casa = elo_casa, elo_fora = elo_fora,
         rd_casa = rd_casa, rd_fora = rd_fora)
}

# Nota (e RD, no Glicko-2) de cada seleção ao fim de cada Copa que disputou
elo_fim_de_copa <- function(e) {
  bind_rows(
    transmute(e, year, date, team = home_team, elo = elo_casa, rd = rd_casa),
    transmute(e, year, date, team = away_team, elo = elo_fora, rd = rd_fora)
  ) |>
    group_by(team, year) |>
    slice_max(date, n = 1, with_ties = FALSE) |>
    ungroup() |>
    select(team, year, elo, rd)
}

# Rótulo de seletor com ícone (?) que mostra a explicação técnica ao passar o mouse
rotulo_ajuda <- function(texto, ...) {
  tagList(
    texto,
    tooltip(
      bs_icon("question-circle-fill", class = "text-primary ms-1"),
      div(...),
      placement = "right",
      options = list(customClass = "copa-tooltip")
    )
  )
}

# ---- UI ---------------------------------------------------------------------

eloUI <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 290,
      radioButtons(
        ns("sistema"),
        rotulo_ajuda(
          "Sistema de rating:",
          tags$b("Elo"), br(),
          "Uma nota R por seleção, atualizada jogo a jogo: R′ = R + K·G·(S − E).", br(), br(),
          tags$b("Glicko-2 (Glickman, 2012)"), br(),
          "Cada seleção tem nota r, desvio RD (incerteza da nota) e volatilidade σ.",
          "Período de avaliação = uma Copa: os jogos da edição usam as notas do início dela",
          "e a atualização é feita de uma vez ao final.", br(),
          "Início: r = 1500, RD = 350, σ = 0,06.", br(),
          "Ausente de uma Copa: RD′ = √(RD² + σ²).", br(),
          "Esperado pré-jogo: E = 1 / (1 + exp(−g(√(φ₁² + φ₂²))·(μ₁ − μ₂))),",
          "com g(φ) = 1 / √(1 + 3φ²/π²), μ = (r − 1500)/173,7178 e φ = RD/173,7178."
        ),
        choices = c("Elo" = "elo", "Glicko-2" = "glicko"), inline = TRUE
      ),
      conditionalPanel(
        "input.sistema == 'elo'", ns = ns,
        sliderInput(
          ns("k"),
          rotulo_ajuda(
            "Fator K (peso de cada jogo):",
            tags$b("Fator K (ganho da atualização)"), br(),
            "Após cada jogo: R′ = R + K·G·(S − E).", br(),
            "S: resultado (1; 0,5; 0).", br(),
            "E = 1 / (1 + 10^(−Δ/400)): resultado esperado, com Δ a diferença de notas.", br(),
            "G: multiplicador pela margem de gols.", br(), br(),
            "K é a variação máxima da nota em um jogo quando G = 1.",
            "K alto: resposta rápida a resultados recentes, maior variância.",
            "K baixo: estimativa estável, convergência lenta.", br(), br(),
            "Referências: o World Football Elo Ratings usa K = 60 em Copas do Mundo;",
            "a FIDE usa de 10 a 40."
          ),
          min = 10, max = 60, value = 40, step = 5
        ),
        checkboxInput(
          ns("margem"),
          rotulo_ajuda(
            "Goleadas valem mais",
            tags$b("Multiplicador G"), br(),
            "G = 1 para vitória por um gol ou empate; G = 1,5 para dois gols;",
            "G = (11 + N)/8 para N ≥ 3 gols de diferença (World Football Elo Ratings).", br(),
            "Desmarcado: G = 1 em todos os jogos."
          ),
          value = TRUE
        )
      ),
      conditionalPanel(
        "input.sistema == 'glicko'", ns = ns,
        sliderInput(
          ns("tau"),
          rotulo_ajuda(
            "Constante do sistema (τ):",
            tags$b("Constante τ"), br(),
            "Limita quanto a volatilidade σ pode mudar entre períodos.", br(),
            "A nova σ′ = exp(x/2), em que x é a raiz de", br(),
            "f(x) = eˣ(Δ² − φ² − v − eˣ) / (2(φ² + v + eˣ)²) − (x − ln σ²)/τ²,", br(),
            "obtida pelo algoritmo de Illinois (tolerância 10⁻⁶).", br(), br(),
            "τ baixo: σ quase constante, notas estáveis diante de resultados atípicos.",
            "τ alto: σ reage mais e a nota oscila mais.", br(),
            "Glickman recomenda valores entre 0,3 e 1,2."
          ),
          min = 0.3, max = 1.2, value = 0.5, step = 0.1
        )
      ),
      sliderInput(
        ns("bonus"),
        rotulo_ajuda(
          "Bônus para o país-sede:",
          tags$b("Vantagem de mando (H)"), br(),
          "Entra apenas no resultado esperado: Δ = (R_casa + H) − R_fora.",
          "A nota armazenada da seleção não muda.", br(),
          "Com notas iguais, H = 100 dá E = 1 / (1 + 10^(−100/400)) ≈ 0,64 para o anfitrião",
          "(o World Football Elo Ratings usa H = 100).", br(),
          "No Glicko-2, H é convertido para a escala interna (H/173,7178) e somado a μ do anfitrião.", br(),
          "Vale quando a seleção joga no próprio país."
        ),
        min = 0, max = 200, value = 100, step = 25
      ),
      div(class = "copa-nota",
          "Toda seleção começa com 1500 pontos. Seleções sucessoras herdam o histórico",
          "(Alemanha Ocidental → Alemanha, União Soviética → Rússia etc.).",
          "Só jogos de Copa entram na conta.")
    ),
    # div simples: o conteúdo ocupa a altura natural e a página rola
    div(
      css_copa(),
      uiOutput(ns("kpis")),
      navset_card_tab(
        nav_panel(
          "Trajetórias",
          selectizeInput(ns("times"), "Seleções:", choices = NULL, multiple = TRUE, width = "100%"),
          plotlyOutput(ns("g_trajetoria"), height = "420px"),
          h5("Ranking histórico", class = "mt-3"),
          DTOutput(ns("t_ranking"))
        ),
        nav_panel(
          "Zebras",
          sliderInput(ns("n_zebras"), "Quantas zebras mostrar:", min = 5, max = 20, value = 12),
          plotlyOutput(ns("g_zebras"), height = "440px"),
          DTOutput(ns("t_zebras"))
        ),
        nav_panel(
          "Máquina do tempo",
          fluidRow(
            column(3, selectInput(ns("time_a"), "Seleção A:", choices = NULL)),
            column(2, selectInput(ns("ano_a"), "Copa:", choices = NULL)),
            column(3, selectInput(ns("time_b"), "Seleção B:", choices = NULL)),
            column(2, selectInput(ns("ano_b"), "Copa:", choices = NULL)),
            column(2, br(), actionButton(ns("jogar"), "Jogar!", class = "btn-success"))
          ),
          uiOutput(ns("kpis_duelo")),
          uiOutput(ns("placar")),
          plotlyOutput(ns("g_placares"), height = "400px"),
          uiOutput(ns("txt_duelo")),
          h5("Placares mais prováveis", class = "mt-3"),
          DTOutput(ns("t_placares"))
        )
      )
    )
  )
}

# ---- Server -----------------------------------------------------------------

eloServer <- function(id, partidas, traduzir = identity, trad_fase = identity) {
  moduleServer(id, function(input, output, session) {

    # Base fixa: seleções sucessoras unificadas e nomes traduzidos
    partidas <- preparar_partidas(partidas, TRUE, traduzir, trad_fase)
    times <- sort(unique(c(partidas$home_team, partidas$away_team)))

    updateSelectizeInput(session, "times", choices = times,
                         selected = traduzir(c("Brazil", "Germany", "Italy", "Argentina", "France")))
    updateSelectInput(session, "time_a", choices = times, selected = traduzir("Brazil"))
    updateSelectInput(session, "time_b", choices = times, selected = traduzir("Spain"))

    # Ranking recalculado sempre que o sistema ou os parâmetros mudam
    glicko <- reactive(identical(input$sistema, "glicko"))
    sis    <- reactive(if (glicko()) "Glicko-2" else "Elo")
    elo <- reactive({
      if (glicko()) calcular_glicko2(partidas, input$tau, input$bonus)
      else calcular_elo(partidas, input$k, input$bonus, input$margem)
    })
    copa <- reactive(elo_fim_de_copa(elo()))

    # Partidas com vencedor, vistas pelo lado de quem ganhou
    vitorias <- reactive({
      elo() |>
        filter(home_score != away_score) |>
        mutate(
          venceu_casa   = home_score > away_score,
          vencedor      = if_else(venceu_casa, home_team, away_team),
          perdedor      = if_else(venceu_casa, away_team, home_team),
          placar        = paste0(pmax(home_score, away_score), "–", pmin(home_score, away_score)),
          prob_vencedor = if_else(venceu_casa, esp_casa, 1 - esp_casa)
        )
    })

    # ---- Indicadores --------------------------------------------------------
    output$kpis <- renderUI({
      fim <- copa(); v <- vitorias()
      atual <- fim |> filter(year == max(year)) |> slice_max(elo, n = 1, with_ties = FALSE)
      pico  <- slice_max(fim, elo, n = 1, with_ties = FALSE)
      zebra <- slice_min(v, prob_vencedor, n = 1, with_ties = FALSE)
      fluidRow(
        kpi(atual$team, paste0("líder ao fim de ", atual$year, " (", fmt(atual$elo, 0), " pts)")),
        kpi(paste(pico$team, pico$year), paste0("maior rating ", sis(), " da história (", fmt(pico$elo, 0), " pts)")),
        kpi(paste0(fmt(100 * mean(v$prob_vencedor > .5), 1), "%"),
            "dos jogos com vencedor foram ganhos pelo favorito"),
        kpi(paste(zebra$vencedor, zebra$placar, zebra$perdedor),
            paste0("maior zebra (", zebra$year, ") · pontuação esperada: ",
                   fmt(100 * zebra$prob_vencedor, 1), "%"))
      )
    })

    # ---- 1. Trajetórias -----------------------------------------------------
    grafico_trajetoria <- reactive({
      d <- filter(copa(), team %in% input$times) |> arrange(year)
      validate(need(nrow(d) > 0, "Escolha ao menos uma seleção."))
      fig <- plotly::plot_ly()
      selecoes <- sort(unique(d$team))
      cores <- grDevices::hcl.colors(length(selecoes), "Dark 3")
      for (i in seq_along(selecoes)) {
        grupo <- filter(d, team == selecoes[i])
        detalhes <- paste0("<b>", grupo$team, " ", grupo$year, "</b><br>",
                           sis(), ": ", fmt(grupo$elo, 0),
                           ifelse(is.na(grupo$rd), "", paste0("<br>RD: ", fmt(grupo$rd, 0))))
        fig <- plotly::add_trace(
          fig, x = grupo$year, y = grupo$elo, type = "scatter", mode = "lines+markers",
          name = selecoes[i], line = list(color = cores[i], width = 2),
          marker = list(color = cores[i], size = 6), text = detalhes, hoverinfo = "text"
        )
      }
      anos <- sort(unique(partidas$year))
      plotly::layout(
        fig,
        xaxis = list(title = "", tickmode = "array", tickvals = anos, ticktext = as.character(anos),
                     tickangle = -45, automargin = TRUE),
        yaxis = list(title = paste(sis(), "ao fim da Copa"), automargin = TRUE),
        showlegend = TRUE, legend = list(orientation = "h", y = -0.25),
        margin = list(t = 24, b = 95),
        shapes = list(list(type = "line", xref = "paper", yref = "y", x0 = 0, x1 = 1,
                           y0 = 1500, y1 = 1500, layer = "below",
                           line = list(color = COR$neutro, dash = "dash", width = 1)))
      )
    })
    output$g_trajetoria <- plotly::renderPlotly(grafico_trajetoria())

    ranking_historico <- reactive({
      tab <- copa() |>
        group_by(`Seleção` = team) |>
        summarise(Copas = n(),
                  `Última Copa` = max(year),
                  `Rating na última Copa` = round(elo[which.max(year)]),
                  `RD na última Copa` = round(rd[which.max(year)]),
                  `Pico` = round(max(elo)),
                  `Copa do pico` = year[which.max(elo)],
                  `Pior Rating` = round(min(elo)),
                  .groups = "drop") |>
        arrange(desc(`Rating na última Copa`))
      if (glicko()) tab else select(tab, -`RD na última Copa`)
    })

    output$t_ranking <- renderDT({
      ranking_historico() |>
        datatable(rownames = FALSE, filter = "top",
                  options = list(pageLength = 10, language = DT_PT),
                  caption = paste("Sistema:", sis())) |>
        formatStyle("Rating na última Copa",
                    background = styleColorBar(c(1200, 2000), "#D5F2EC"),
                    backgroundSize = "98% 70%", backgroundRepeat = "no-repeat",
                    backgroundPosition = "center")
    })

    # ---- 2. Zebras ----------------------------------------------------------
    zebras <- reactive({
      vitorias() |>
        slice_min(prob_vencedor, n = input$n_zebras, with_ties = FALSE) |>
        mutate(jogo = paste0(vencedor, " ", placar, " ", perdedor, " (", year, ")"),
               fase = if_else(mata_mata, "Mata-mata", "Fase de grupos"))
    })

    grafico_zebras <- reactive({
      z <- zebras()
      cores <- c("Fase de grupos" = COR$principal, "Mata-mata" = COR$apoio)
      fig <- plotly::plot_ly()
      for (fase_atual in intersect(names(cores), z$fase)) {
        grupo <- filter(z, fase == fase_atual)
        detalhes <- paste0("<b>", grupo$jogo, "</b><br>", grupo$fase_pt,
                           "<br>Pontuação esperada antes do jogo: ",
                           fmt(100 * grupo$prob_vencedor, 1), "%")
        fig <- plotly::add_bars(
          fig, x = 100 * grupo$prob_vencedor, y = grupo$jogo, orientation = "h",
          name = fase_atual, marker = list(color = cores[[fase_atual]]),
          text = detalhes, hoverinfo = "text"
        )
      }
      fig |>
        plotly::layout(
          xaxis = list(title = "Pontuação esperada antes do jogo (%)", rangemode = "tozero"),
          yaxis = list(title = "", type = "category", automargin = TRUE,
                       categoryorder = "array", categoryarray = rev(unique(z$jogo))),
          barmode = "overlay", bargap = 0.3, showlegend = TRUE,
          margin = list(t = 55, b = 55, r = 20),
          legend = list(orientation = "h", x = 1, xanchor = "right", y = 1.02, yanchor = "bottom")
        ) |>
        plotly::config(displayModeBar = FALSE)
    })
    output$g_zebras <- plotly::renderPlotly(grafico_zebras())

    output$t_zebras <- renderDT({
      zebras() |>
        transmute(Copa = year, Fase = fase_pt, Vencedor = vencedor, Placar = placar,
                  Perdedor = perdedor, `Pontuação esperada do vencedor (%)` = round(100 * prob_vencedor, 1),
                  `Diferença de Rating` = round(abs(dif_elo))) |>
        datatable(rownames = FALSE, options = list(pageLength = 10, language = DT_PT))
    })

    # ---- 3. Máquina do tempo ------------------------------------------------
    # Ao trocar a seleção, a lista de Copas passa a ser as que ela disputou
    anos_de <- function(time) sort(unique(partidas$year[partidas$home_team == time |
                                                          partidas$away_team == time]),
                                   decreasing = TRUE)
    observeEvent(input$time_a, {
      anos <- anos_de(input$time_a)
      updateSelectInput(session, "ano_a", choices = anos,
                        selected = if (1970 %in% anos) 1970 else anos[1])
    })
    observeEvent(input$time_b, {
      anos <- anos_de(input$time_b)
      updateSelectInput(session, "ano_b", choices = anos,
                        selected = if (2010 %in% anos) 2010 else anos[1])
    })

    # Converte diferença de nota em gols esperados:
    #   saldo esperado = beta * dif_elo (regressão pela origem nas partidas reais)
    #   total de gols  = média de gols por jogo nas duas Copas escolhidas
    # e cada seleção marca gols segundo uma Poisson independente.
    duelo <- reactive({
      req(input$time_a, input$ano_a, input$time_b, input$ano_b)
      e <- elo(); fim <- copa()
      ra <- fim$elo[fim$team == input$time_a & fim$year == as.integer(input$ano_a)]
      rb <- fim$elo[fim$team == input$time_b & fim$year == as.integer(input$ano_b)]
      req(length(ra) == 1, length(rb) == 1)   # evita estado intermediário dos seletores

      beta  <- unname(coef(lm(I(home_score - away_score) ~ 0 + dif_elo, data = e)))
      epoca <- e$year %in% as.integer(c(input$ano_a, input$ano_b))
      total <- mean(e$home_score[epoca] + e$away_score[epoca])
      saldo <- beta * (ra - rb)
      la <- max(0.15, (total + saldo) / 2)
      lb <- max(0.15, (total - saldo) / 2)

      grade <- expand.grid(ga = 0:10, gb = 0:10)
      grade$prob <- dpois(grade$ga, la) * dpois(grade$gb, lb)
      grade$prob <- grade$prob / sum(grade$prob)

      list(a = paste(input$time_a, input$ano_a), b = paste(input$time_b, input$ano_b),
           ra = ra, rb = rb, la = la, lb = lb, beta = beta, grade = grade,
           p_a = sum(grade$prob[grade$ga > grade$gb]),
           p_e = sum(grade$prob[grade$ga == grade$gb]),
           p_b = sum(grade$prob[grade$ga < grade$gb]))
    })

    output$kpis_duelo <- renderUI({
      d <- duelo()
      fluidRow(
        kpi(paste0(fmt(100 * d$p_a, 1), "%"), paste0("vitória de ", d$a, " (", sis(), " ", fmt(d$ra, 0), ")"), 4),
        kpi(paste0(fmt(100 * d$p_e, 1), "%"), "empate no tempo normal", 4),
        kpi(paste0(fmt(100 * d$p_b, 1), "%"), paste0("vitória de ", d$b, " (", sis(), " ", fmt(d$rb, 0), ")"), 4)
      )
    })

    # A mudança de confronto ou dos parâmetros ativos invalida o placar sorteado.
    sorteio <- reactiveVal(NULL)
    observeEvent(
      list(input$time_a, input$ano_a, input$time_b, input$ano_b,
           input$sistema, input$bonus, if (glicko()) input$tau else list(input$k, input$margem)),
      sorteio(NULL), ignoreInit = TRUE, priority = 10
    )

    observeEvent(input$jogar, {
      d <- duelo()
      gols <- c(rpois(1, d$la), rpois(1, d$lb))
      penaltis <- if (gols[1] == gols[2]) paste0(" (", sample(c(d$a, d$b), 1), " vence nos pênaltis)") else ""
      sorteio(paste0(d$a, " ", gols[1], " × ", gols[2], " ", d$b, penaltis))
    })
    output$placar <- renderUI({
      resultado <- sorteio()
      if (is.null(resultado)) {
        return(div(class = "copa-placar", "Clique em Jogar! para sortear um placar"))
      }
      div(class = "copa-placar", resultado)
    })

    grafico_placares <- reactive({
      d <- duelo()
      gr <- filter(d$grade, ga <= 6, gb <= 6)
      prob <- as.matrix(xtabs(I(100 * prob) ~ gb + ga, data = gr))
      rotulos <- matrix(paste0(fmt(as.vector(prob), 1), "%"), nrow = nrow(prob))
      detalhes <- matrix("", nrow = nrow(prob), ncol = ncol(prob))
      detalhes[cbind(gr$gb + 1L, gr$ga + 1L)] <-
        paste0(d$a, " ", gr$ga, " × ", gr$gb, " ", d$b, "<br>", fmt(100 * gr$prob, 1), "%")

      plotly::plot_ly(
        x = 0:6, y = 0:6, z = prob, type = "heatmap",
        colorscale = list(list(0, "#FFFFFF"), list(1, COR$principal)),
        zmin = 0, xgap = 1, ygap = 1, colorbar = list(title = "%"),
        text = rotulos, texttemplate = "%{text}", hovertext = detalhes,
        hovertemplate = "%{hovertext}<extra></extra>"
      ) |>
        plotly::layout(
          xaxis = list(title = paste("Gols de", d$a), dtick = 1, zeroline = FALSE, automargin = TRUE),
          yaxis = list(title = paste("Gols de", d$b), dtick = 1, zeroline = FALSE, automargin = TRUE),
          margin = list(t = 20)
        )
    })
    output$g_placares <- plotly::renderPlotly(grafico_placares())

    output$txt_duelo <- renderUI({
      d <- duelo()
      div(class = "copa-nota",
          paste0("Gols esperados: ", fmt(d$la), " × ", fmt(d$lb), ". Cada 100 pontos de rating ",
                 "de vantagem equivalem a ", fmt(100 * d$beta), " gol de saldo, relação estimada ",
                 "nas partidas reais. Campo neutro, sem bônus de sede."))
    })

    output$t_placares <- renderDT({
      d <- duelo()
      d$grade |>
        slice_max(prob, n = 10, with_ties = FALSE) |>
        # placar em negrito, para não se confundir com o ano ao lado do nome da seleção
        transmute(Placar = paste0(d$a, " &nbsp;<b>", ga, " × ", gb, "</b>&nbsp; ", d$b),
                  `Probabilidade (%)` = round(100 * prob, 1)) |>
        datatable(rownames = FALSE, escape = FALSE,
                  options = list(dom = "t", language = DT_PT))
    })
  })
}
