# =============================================================================
# aba_rivais.R — Aba "Carrasco e freguês"
#
# Pergunta da aba: contra quem cada seleção sofre e de quem ela sempre ganha?
#   1. Carrascos e fregueses ... retrospecto da seleção contra cada adversário
#   2. Rede de confrontos ...... a seleção e todos os adversários que já enfrentou
#
# Uso no app:
#   nav_panel("Carrasco e freguês", rivaisUI("rivais"))                 # ui
#   rivaisServer("rivais", m_df, traduzir_selecao, traduzir_fase)       # server
#
# Depende de code/aba_utils.R. Usa apenas a base de partidas (m_df).
# Pacotes adicionais: plotly, DT e visNetwork.
# =============================================================================

library(shiny)
library(bslib)
library(dplyr)
library(plotly)
library(DT)
library(visNetwork)

# ---- Opções dos seletores ---------------------------------------------------

OPC_CRITERIO <- c("Saldo de vitórias (V − D)" = "saldo_v",
                  "Aproveitamento (%)"        = "aprov",
                  "Saldo de gols"             = "saldo_gols")
CORES_STATUS <- c("Freguês" = "#18BC9C", "Equilíbrio" = "#95A5A6", "Carrasco" = "#E74C3C")

# ---- Funções de análise -----------------------------------------------------

# Uma linha por seleção em cada partida, com o resultado do ponto de vista dela.
# Se `penaltis_decidem` for TRUE, quem venceu a disputa de pênaltis fica com a
# vitória quando o vencedor está identificado. Em caso contrário, vale o placar do jogo.
confrontos_longos <- function(partidas, penaltis_decidem = TRUE) {
  lado <- function(time, adv, gp, gc) {
    transmute(partidas, year,
              team = {{ time }}, adversario = {{ adv }}, gp = {{ gp }}, gc = {{ gc }},
              penaltis, winning_team)
  }
  bind_rows(
    lado(home_team, away_team, home_score, away_score),
    lado(away_team, home_team, away_score, home_score)
  ) |>
    mutate(
      resultado = case_when(
        gp > gc ~ "Vitória",
        gp < gc ~ "Derrota",
        penaltis_decidem & penaltis & winning_team == team ~ "Vitória",
        penaltis_decidem & penaltis & winning_team == adversario ~ "Derrota",
        TRUE ~ "Empate"
      )
    )
}

# Retrospecto de cada seleção contra cada adversário
resumir_pares <- function(jogos) {
  jogos |>
    group_by(team, adversario) |>
    summarise(
      J = n(),
      V = sum(resultado == "Vitória"),
      E = sum(resultado == "Empate"),
      D = sum(resultado == "Derrota"),
      GP = sum(gp), GC = sum(gc),
      primeiro = min(year), ultimo = max(year),
      .groups = "drop"
    ) |>
    mutate(
      saldo_v    = V - D,
      saldo_gols = GP - GC,
      aprov      = 100 * (3 * V + E) / (3 * J),
      status     = factor(case_when(V > D ~ "Freguês", V < D ~ "Carrasco", TRUE ~ "Equilíbrio"),
                          levels = names(CORES_STATUS)),
      retrospecto = paste0(J, if_else(J == 1, " jogo", " jogos"), "<br>",
                           "Vitórias: ", V, " · Empates: ", E, " · Derrotas: ", D, "<br>",
                           "Gols marcados: ", GP, " · Gols sofridos: ", GC)
    )
}

# ---- UI ---------------------------------------------------------------------

# Item de legenda: quadrado colorido seguido do rótulo
legenda_cor <- function(cor, texto) {
  span(
    style = "margin-right:14px; white-space:nowrap;",
    span(style = paste0("display:inline-block; width:12px; height:12px; border-radius:2px; ",
                        "margin-right:5px; vertical-align:middle; background:", cor, ";")),
    texto
  )
}

rivaisUI <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 290,
      selectInput(ns("time"), "Selecione a seleção:", choices = NULL),
      sliderInput(ns("anos"), "Período das Copas:", min = 1930, max = 2018,
                  value = c(1930, 2018), step = 4, sep = ""),
      sliderInput(ns("min_jogos"), "Mínimo de confrontos no retrospecto:", min = 1, max = 5, value = 2, step = 1),
      selectInput(ns("criterio"), "Critério de ordenação:", OPC_CRITERIO)
    ),
    # div simples: o conteúdo ocupa a altura natural e a página rola
    div(
      css_copa(),
      uiOutput(ns("kpis")),
      tags$p(
        class = "copa-nota",
        "No retrospecto, um vencedor válido nos pênaltis conta como vitória. Os gols da disputa ficam fora do placar."
      ),
      tags$p(
        class = "copa-nota",
        paste(
          "Esta aba reúne Alemanha Ocidental com Alemanha, União Soviética com Rússia,",
          "Tchecoslováquia com República Tcheca e Iugoslávia, RF da Iugoslávia e Sérvia e Montenegro com Sérvia.",
          "A Alemanha Oriental é analisada separadamente."
        )
      ),
      navset_card_tab(
        nav_panel(
          "Carrascos e fregueses",
          plotlyOutput(ns("g_retrospecto"), height = "480px"),
          h5("Retrospecto completo", class = "mt-3"),
          DTOutput(ns("t_retrospecto"))
        ),
        nav_panel(
          "Rede de confrontos",
          # Legenda à esquerda e seletor à direita, na mesma linha
          div(
            style = paste("display:flex; justify-content:space-between; align-items:center;",
                          "flex-wrap:wrap; gap:12px; margin:8px 0;"),
            div(class = "copa-nota", style = "margin-top:0;",
                legenda_cor(COR$apoio, "Seleção escolhida"),
                legenda_cor(CORES_STATUS[["Freguês"]], "Fregueses"),
                legenda_cor(CORES_STATUS[["Carrasco"]], "Carrascos"),
                legenda_cor("#5D6D7E", "Retrospecto equilibrado")),
            # copa-slider-linha zera a margem inferior do slider, para alinhar com a legenda
            div(style = "width:300px; margin-right:90px;", class = "copa-slider-linha",
                sliderInput(ns("min_rede"), "Número mínimo de partidas:",
                            min = 1, max = 6, value = 1, step = 1))
          ),
          visNetworkOutput(ns("rede"), height = "640px"),
          h5("Confrontos da seleção", class = "mt-3"),
          DTOutput(ns("t_rede"))
        )
      )
    )
  )
}

# ---- Server -----------------------------------------------------------------

rivaisServer <- function(id, partidas, traduzir = identity, trad_fase = identity) {
  moduleServer(id, function(input, output, session) {

    # Aplica os agrupamentos históricos de aba_utils.R antes do retrospecto.
    partidas_nomeadas <- reactive({
      preparar_partidas(partidas, unificar = TRUE, traduzir = traduzir, trad_fase = trad_fase)
    })
    time_padrao <- traduzir("Brazil")

    # Preenche a lista de seleções
    observeEvent(partidas_nomeadas(), {
      p     <- partidas_nomeadas()
      times <- sort(unique(c(p$home_team, p$away_team)))
      atual <- isolate(input$time)
      updateSelectInput(session, "time", choices = times,
                        selected = if (isTRUE(atual %in% times)) atual else time_padrao)
    })

    # Jogos do período (formato longo) e retrospecto de todos os pares
    jogos <- reactive({
      partidas_nomeadas() |>
        filter(year >= input$anos[1], year <= input$anos[2]) |>
        confrontos_longos(penaltis_decidem = TRUE)
    })
    pares <- reactive(resumir_pares(jogos()))

    rot_criterio <- reactive(names(OPC_CRITERIO)[OPC_CRITERIO == input$criterio])

    # Retrospecto da seleção escolhida contra todos os adversários do período
    do_time_todos <- reactive({
      req(input$time)
      d <- filter(pares(), team == input$time)
      validate(need(nrow(d) > 0, paste(input$time, "não jogou Copas no período escolhido.")))
      mutate(d, valor = .data[[input$criterio]])
    })
    # ... e só os que atingem o mínimo de confrontos
    do_time_filtrado <- reactive({
      filter(do_time_todos(), J >= input$min_jogos)
    })
    do_time <- reactive({
      d <- do_time_filtrado()
      validate(need(nrow(d) > 0, "Nenhum adversário com esse mínimo de confrontos."))
      d
    })

    # ---- Indicadores --------------------------------------------------------
    output$kpis <- renderUI({
      todos <- do_time_todos()
      d <- do_time_filtrado()
      fregues  <- d |> filter(status == "Freguês") |> arrange(desc(valor), desc(J)) |> head(1)
      carrasco <- d |> filter(status == "Carrasco") |> arrange(valor, desc(J)) |> head(1)
      frequente <- todos |> arrange(desc(J)) |> head(1)
      cartao <- function(linha, rotulo_kpi) {
        if (nrow(linha) == 0) kpi("nenhum", rotulo_kpi)
        else kpi(linha$adversario, paste0(rotulo_kpi, " (", linha$V, "V ", linha$E, "E ", linha$D, "D)"))
      }
      fluidRow(
        cartao(fregues, "maior freguês"),
        cartao(carrasco, "maior carrasco"),
        kpi(frequente$adversario, paste0("adversário mais frequente (", frequente$J,
                                       if (frequente$J == 1L) " jogo)" else " jogos)")),
        kpi(paste0(fmt(100 * (3 * sum(todos$V) + sum(todos$E)) / (3 * sum(todos$J)), 1), "%"),
            paste0("aproveitamento em ", sum(todos$J), " jogos contra ", nrow(todos), " adversários"))
      )
    })

    # ---- 1. Carrascos e fregueses -------------------------------------------
    grafico_retrospecto <- reactive({
      d <- do_time() |> arrange(desc(valor), desc(saldo_gols))
      if (nrow(d) > 24L) d <- bind_rows(head(d, 12L), tail(d, 12L))

      fig <- plotly::plot_ly()
      for (relacao in intersect(names(CORES_STATUS), as.character(d$status))) {
        grupo <- filter(d, status == relacao)
        texto <- paste0("<b>", input$time, " × ", grupo$adversario, "</b><br>",
                        grupo$retrospecto, "<br>", grupo$primeiro, " a ", grupo$ultimo)
        fig <- plotly::add_bars(
          fig, x = grupo$valor, y = grupo$adversario, orientation = "h",
          name = relacao, marker = list(color = CORES_STATUS[[relacao]]),
          text = texto, hoverinfo = "text"
        )
      }

      percentual <- identical(input$criterio, "aprov")
      referencia <- if (percentual) 50 else 0
      fig |>
        plotly::layout(
          title = list(text = paste("Retrospecto de", input$time, "por adversário"), x = 0.01),
          font = list(color = COR$principal),
          margin = list(t = 90, b = 60, r = 20),
          barmode = "overlay", bargap = 0.3,
          xaxis = list(title = rot_criterio(), zeroline = FALSE,
                       ticksuffix = if (percentual) "%" else ""),
          yaxis = list(title = "", type = "category", categoryorder = "array",
                       categoryarray = rev(d$adversario), automargin = TRUE),
          showlegend = TRUE,
          legend = list(orientation = "h", x = 1, xanchor = "right", y = 1.02, yanchor = "bottom"),
          shapes = list(list(type = "line", xref = "x", yref = "paper",
                             x0 = referencia, x1 = referencia, y0 = 0, y1 = 1,
                             line = list(color = "#444444", width = 1)))
        ) |>
        plotly::config(displayModeBar = FALSE)
    })
    output$g_retrospecto <- plotly::renderPlotly(grafico_retrospecto())

    output$t_retrospecto <- renderDT({
      do_time() |>
        arrange(desc(valor), desc(J)) |>
        transmute(`Adversário` = adversario, `Relação` = as.character(status),
                  Jogos = J, `Vitórias` = V, Empates = E, Derrotas = D,
                  `Gols marcados` = GP, `Gols sofridos` = GC, `Saldo V−D` = saldo_v,
                  `Aprov. (%)` = round(aprov, 1), `Primeiro` = primeiro, `Último` = ultimo) |>
        datatable(rownames = FALSE, filter = "top",
                  options = list(pageLength = 8, language = DT_PT)) |>
        formatStyle("Relação", color = styleEqual(names(CORES_STATUS), unname(CORES_STATUS)),
                    fontWeight = "bold")
    })

    # ---- 2. Rede de confrontos ----------------------------------------------
    # Rede centrada na seleção escolhida: só ela e os adversários que já enfrentou
    # (com pelo menos N partidas), ordenados por relação para agrupar as cores.
    arestas <- reactive({
      req(input$time)
      pares() |>
        filter(team == input$time, J >= input$min_rede) |>
        mutate(cor = unname(c(CORES_STATUS[c("Freguês", "Carrasco")],
                              "Equilíbrio" = "#5D6D7E")[as.character(status)])) |>
        arrange(status, desc(J))
    })

    output$rede <- renderVisNetwork({
      a <- arestas()
      validate(need(nrow(a) > 0, "Nenhum adversário com esse número mínimo de partidas."))

      # Posições fixas (sem simulação física), com a escolhida no centro.
      # Os adversários são distribuídos em anéis elípticos: quem tem mais jogos fica
      # mais perto do centro (anel 1 = 8 seleções, anel 2 = 16, anel 3 = 24, ...).
      # Dentro de cada anel, a ordem segue a relação, para agrupar as cores. Um
      # pequeno deslocamento fixo de ângulo e raio evita o aspecto de roda perfeita.
      n <- nrow(a)
      a <- a |>
        arrange(desc(J), status) |>
        mutate(anel = findInterval(seq_len(n), c(1, 9, 25, 49, 81))) |>
        group_by(anel) |>
        arrange(status, desc(J), .by_group = TRUE) |>
        mutate(pos = row_number(), no_anel = n()) |>
        ungroup() |>
        mutate(
          ang  = 2 * pi * (pos - 1 + 0.18 * sin(3 * pos + anel)) / no_anel + 0.7 * anel,
          raio = (190 * anel + 20) * (1 + 0.05 * cos(2.3 * pos + anel)),
          x    = raio * cos(ang),
          y    = 0.62 * raio * sin(ang)
        )

      adversarios <- tibble(
        id = a$adversario, label = a$adversario, value = a$J,
        x = a$x, y = a$y,
        title = paste0("<b>", input$time, " × ", a$adversario, "</b><br>", a$retrospecto),
        color.background = a$cor, color.border = a$cor,
        borderWidth = 1, font.size = 20
      )
      centro <- tibble(
        id = input$time, label = input$time, value = 1.5 * max(a$J),
        x = 0, y = 0,
        title = paste0("<b>", input$time, "</b><br>", sum(a$J), " jogos contra ", n, " adversários"),
        color.background = COR$apoio, color.border = COR$principal,
        borderWidth = 4, font.size = 30
      )
      nos <- bind_rows(centro, adversarios) |>
        mutate(color.highlight.background = color.background,
               color.highlight.border     = COR$principal,
               color.hover.background     = color.background,
               color.hover.border         = COR$principal)

      lig <- a |>
        transmute(from = team, to = adversario, value = J, color = cor,
                  title = paste0("<b>", team, " × ", adversario, "</b><br>", retrospecto))

      visNetwork(nos, lig) |>
        # drawThreshold baixo: os nomes continuam visíveis mesmo com o zoom afastado
        visNodes(shape = "dot",
                 scaling = list(min = 12, max = 40, label = list(enabled = FALSE, drawThreshold = 1))) |>
        visEdges(smooth = FALSE, scaling = list(min = 1, max = 8)) |>
        visPhysics(enabled = FALSE) |>
        visInteraction(hover = TRUE, navigationButtons = TRUE)
    })

    output$t_rede <- renderDT({
      arestas() |>
        arrange(desc(J)) |>
        transmute(`Adversário` = adversario, `Relação` = as.character(status), Jogos = J,
                  `Vitórias` = V, Empates = E, Derrotas = D,
                  `Gols marcados` = GP, `Gols sofridos` = GC,
                  `Primeiro` = primeiro, `Último` = ultimo) |>
        datatable(rownames = FALSE, options = list(pageLength = 8, language = DT_PT))
    })
  })
}
