# =============================================================================
# aba_rivais.R — Aba "Crescimento do Evento"
#
# Pergunta da aba: jogos decididos na prorrogação e nos pênaltis ao longo das edições
#
# Uso no app:
#   prorrogacaoUI("prorrogacao", worldcups)                      # ui
#   prorrogacaoServer("prorrogacao", worldcups, wcmatches)       # server
#
# Pacotes adicionais: DT.
# =============================================================================

fase_pt <- function(stage) {
  s <- trimws(as.character(stage))
  fixas <- c("Final" = "Final",
             "Third place" = "Disputa do terceiro lugar",
             "Semifinals" = "Semifinais",
             "Quarterfinals" = "Quartas de final",
             "Round of 16" = "Oitavas de final",
             "Final Round" = "Fase final")
  out <- unname(fixas[s])
  grupo <- grepl("^Group ", s)
  out[grupo] <- paste0("Fase de grupos (Grupo ", sub("^Group ", "", s[grupo]), ")")
  out[is.na(out)] <- s[is.na(out)]
  out
}

traduzir_sede_copa <- function(host) {
  vapply(as.character(host), function(h) {
    partes <- trimws(strsplit(h, ",", fixed = TRUE)[[1]])
    partes[partes == "USA"] <- "United States"
    paste(traduzir_selecao(partes), collapse = ", ")
  }, character(1), USE.NAMES = FALSE)
}

prorrogacaoUI <- function(id, worldcups) {
  ns <- NS(id)
  anos <- sort(unique(worldcups$year))
  
  nav_panel(
    title = "Prorrogação e pênaltis",
    layout_sidebar(
      sidebar = sidebar(
        checkboxGroupInput(
          ns("indicadores"), "Indicadores",
          choices = c("Prorrogação" = "prorrogacao", "Pênaltis" = "penaltis"),
          selected = c("prorrogacao", "penaltis")
        ),
        sliderInput(
          ns("periodo"), "Período",
          min = min(anos), max = max(anos),
          value = range(anos), step = 4, sep = ""
        )
      ),
      card(
        fill = FALSE,
        card_header(textOutput(ns("titulo_grafico"), inline = TRUE)),
        div(style = "overflow-x: auto; width: 100%;",
            uiOutput(ns("grafico_ui"))),
        tags$p(
          class = "text-muted small mt-2",
          paste(
            "Pelas regras, um jogo decidido nos pênaltis também teve prorrogação, mas na base",
            "ele aparece só como pênaltis. Assim, Prorrogação conta os jogos decididos antes",
            "dos pênaltis. Empates de mata-mata sem decisão registrada na base não entram."
          )
        )
      ),
      card(
        fill = FALSE,
        card_header("Edições"),
        tags$p(class = "text-muted small",
               "Clique em uma edição para ver os jogos dela logo abaixo."),
        DT::DTOutput(ns("tabela_edicoes"))
      ),
      card(
        fill = FALSE,
        card_header(textOutput(ns("titulo_jogos"), inline = TRUE)),
        uiOutput(ns("jogos_ui"))
      )
    )
  )
}

prorrogacaoServer <- function(id, worldcups, wcmatches) {
  moduleServer(id, function(input, output, session) {
    obter <- function(x) if (is.function(x)) x() else x
    rotulos <- c(prorrogacao = "Prorrogação", penaltis = "Pênaltis")
    
    partidas <- reactive({
      m <- obter(wcmatches)
      cond <- as.character(m$win_conditions)
      cond[is.na(cond)] <- ""
      decisao <- ifelse(grepl("penalt", cond, ignore.case = TRUE), "penaltis",
                        ifelse(grepl("AET", cond, fixed = TRUE), "prorrogacao", "normal"))
      
      vencedor <- as.character(m$winning_team)
      vencedor[is.na(vencedor) | vencedor == ""] <- "Empate"
      
      decisao_txt <- ifelse(
        decisao == "penaltis",
        trimws(paste("Pênaltis", sub(".*penalties\\s*", "", cond, ignore.case = TRUE))),
        ifelse(decisao == "prorrogacao", "Prorrogação",
               ifelse(vencedor == "Empate", "Empate", "Tempo normal"))
      )
      
      # Nomes das seleções em português (a lógica acima usa os valores originais)
      ganhou <- vencedor != "Empate"
      if (any(ganhou)) vencedor[ganhou] <- traduzir_selecao(vencedor[ganhou])
      
      data.frame(
        year = m$year, fase = fase_pt(m$stage), data = as.Date(m$date),
        mandante = traduzir_selecao(m$home_team),
        visitante = traduzir_selecao(m$away_team),
        gm = m$home_score, gv = m$away_score,
        vencedor = vencedor, decisao = decisao, decisao_txt = decisao_txt,
        stringsAsFactors = FALSE
      )
    })
    
    por_edicao <- reactive({
      req(input$periodo)
      wc <- obter(worldcups)
      p <- partidas()
      d <- data.frame(year = wc$year, host = traduzir_sede_copa(wc$host),
                      campeao = traduzir_selecao(wc$winner),
                      jogos = wc$games, stringsAsFactors = FALSE)
      d$prorrogacao <- vapply(d$year, function(a) {
        sum(p$year == a & p$decisao == "prorrogacao")
      }, integer(1))
      d$penaltis <- vapply(d$year, function(a) {
        sum(p$year == a & p$decisao == "penaltis")
      }, integer(1))
      d <- d[d$year >= input$periodo[1] & d$year <= input$periodo[2], ]
      d[order(d$year), ]
    })
    
    marcados <- reactive(names(rotulos)[names(rotulos) %in% input$indicadores])
    
    longo <- reactive({
      validate(need(length(marcados()) > 0, "Selecione ao menos um indicador."))
      d <- por_edicao()
      validate(need(nrow(d) > 0, "Nenhuma edição no período escolhido."))
      do.call(rbind, lapply(marcados(), function(k) {
        data.frame(year = d$year, tipo = rotulos[[k]], n = d[[k]],
                   stringsAsFactors = FALSE)
      }))
    })
    
    output$titulo_grafico <- renderText({
      m <- marcados()
      if (length(m) == 1 && m == "prorrogacao") {
        "Jogos decididos na prorrogação por edição"
      } else if (length(m) == 1 && m == "penaltis") {
        "Jogos decididos nos pênaltis por edição"
      } else {
        "Jogos decididos na prorrogação e nos pênaltis por edição"
      }
    })
    
    output$grafico_ui <- renderUI({
      k <- max(1, length(marcados()))
      largura <- max(700, nrow(por_edicao()) * (50 + 30 * k))
      plotOutput(session$ns("grafico"), width = paste0(largura, "px"),
                 height = "420px")
    })
    
    output$grafico <- renderPlot({
      d <- longo()
      d$ano <- factor(d$year)
      d$tipo <- factor(d$tipo, levels = unname(rotulos))
      
      ggplot2::ggplot(d, ggplot2::aes(x = ano, y = n, fill = tipo)) +
        ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8),
                          width = 0.7) +
        # Número no topo de cada coluna
        ggplot2::geom_text(ggplot2::aes(label = n),
                           position = ggplot2::position_dodge(width = 0.8),
                           vjust = -0.6, size = 3.5, colour = "grey20") +
        ggplot2::scale_fill_manual(values = c("Prorrogação" = "#2c7fb8",
                                              "Pênaltis" = "#e6550d")) +
        ggplot2::scale_y_continuous(
          expand = ggplot2::expansion(mult = c(0, 0.15))
        ) +
        ggplot2::labs(x = "Edição", y = "Jogos", fill = NULL) +
        ggplot2::theme_minimal(base_size = 14) +
        ggplot2::theme(legend.position = "bottom",
                       axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
    })
    
    output$tabela_edicoes <- DT::renderDT({
      d <- por_edicao()
      DT::datatable(
        data.frame(
          Edição = as.character(d$year),
          Sede = d$host,
          Campeão = d$campeao,
          Jogos = d$jogos,
          `Decididos na prorrogação` = d$prorrogacao,
          `Decididos nos pênaltis` = d$penaltis,
          check.names = FALSE,
          stringsAsFactors = FALSE
        ),
        rownames = FALSE, filter = "top", selection = "single", class = "hover",
        options = list(paging = FALSE, language = DT_PT)
      )
    })
    
    edicao_selecionada <- reactive({
      d <- por_edicao()
      i <- input$tabela_edicoes_rows_selected
      if (length(i) != 1 || i > nrow(d)) return(NULL)
      d[i, ]
    })
    
    output$titulo_jogos <- renderText({
      e <- edicao_selecionada()
      if (is.null(e)) "Jogos da edição"
      else paste0("Jogos da Copa de ", e$year, " (", e$host, ")")
    })
    
    output$jogos_ui <- renderUI({
      if (is.null(edicao_selecionada())) {
        tags$p(class = "text-muted",
               "Clique em uma edição na tabela acima para ver os jogos.")
      } else {
        DT::DTOutput(session$ns("tabela_jogos"))
      }
    })
    
    output$tabela_jogos <- DT::renderDT({
      e <- edicao_selecionada()
      req(e)
      p <- partidas()
      p <- p[p$year == e$year, ]
      p <- p[order(p$data), ]
      DT::datatable(
        data.frame(
          Fase = p$fase,
          Data = format(p$data, "%d/%m/%Y"),
          Mandante = p$mandante,
          Placar = paste(p$gm, "x", p$gv),
          Visitante = p$visitante,
          Resultado = p$vencedor,
          `Decisão` = p$decisao_txt,
          check.names = FALSE,
          stringsAsFactors = FALSE
        ),
        rownames = FALSE, filter = "top",
        options = list(paging = FALSE, language = DT_PT)
      )
    })
  })
}
