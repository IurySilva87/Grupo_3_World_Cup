# =============================================================================
# aba_rivais.R — Aba "Crescimento do Evento"
#
# Pergunta da aba: Qual a taxa de crescimento que o evento teve ao longo de suas edições?
#
# Uso no app:
#   crescimentoUI("crescimento", worldcups)                       # ui
#   crescimentoServer("crescimento", worldcups, wcmatches)       # server
#
# Pacotes adicionais: DT.
# =============================================================================

crescimentoUI <- function(id, worldcups) {
  ns <- NS(id)
  anos <- sort(unique(worldcups$year))
  
  nav_panel(
    title = "Seleções e jogos por edição",
    layout_sidebar(
      sidebar = sidebar(
        checkboxGroupInput(
          ns("metricas"), "Indicadores",
          choices = c("Jogos" = "games", "Seleções" = "teams"),
          selected = c("games", "teams")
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
            uiOutput(ns("grafico_ui")))
      ),
      card(
        fill = FALSE,
        card_header("Jogos disputados pelo campeão"),
        div(style = "overflow-x: auto; width: 100%;",
            uiOutput(ns("grafico_campeao_ui")))
      ),
      card(
        fill = FALSE,
        card_header("Dados"),
        DT::DTOutput(ns("tabela"))
      )
    )
  )
}

crescimentoServer <- function(id, worldcups, wcmatches) {
  moduleServer(id, function(input, output, session) {
    obter <- function(x) if (is.function(x)) x() else x
    rotulos <- c(games = "Jogos", teams = "Seleções")
    
    base <- reactive({
      req(input$periodo)
      wc <- obter(worldcups)
      d <- data.frame(year = wc$year, host = traduzir_sede_copa(wc$host),
                      teams = wc$teams, games = wc$games,
                      stringsAsFactors = FALSE)
      d <- d[d$year >= input$periodo[1] & d$year <= input$periodo[2], ]
      d[order(d$year), ]
    })
    
    longo <- reactive({
      validate(need(length(input$metricas) > 0, "Selecione ao menos um indicador."))
      d <- base()
      do.call(rbind, lapply(input$metricas, function(met) {
        data.frame(year = d$year, host = d$host,
                   metrica = rotulos[[met]], valor = d[[met]],
                   stringsAsFactors = FALSE)
      }))
    })
    
    output$titulo_grafico <- renderText({
      marcados <- names(rotulos)[names(rotulos) %in% input$metricas]
      if (length(marcados) == 0) return("Jogos e seleções por edição")
      partes <- unname(rotulos[marcados])
      if (length(partes) == 2) partes[2] <- tolower(partes[2])
      paste(paste(partes, collapse = " e "), "por edição")
    })
    
    output$grafico_ui <- renderUI({
      n_edicoes <- nrow(base())
      largura <- max(700, n_edicoes * 70)
      altura <- max(1, length(input$metricas)) * 340
      plotOutput(session$ns("grafico"), width = paste0(largura, "px"),
                 height = paste0(altura, "px"))
    })
    
    output$grafico <- renderPlot({
      d <- longo()
      d$ano <- factor(d$year)
      d$metrica <- factor(d$metrica, levels = unname(rotulos))
      
      g <- ggplot2::ggplot(d, ggplot2::aes(x = ano, y = valor, fill = metrica,
                                           colour = metrica, group = metrica))
      g +
        ggplot2::geom_col(width = 0.7) +
        ggplot2::geom_text(ggplot2::aes(label = valor), vjust = -0.6,
                           size = 3.5, colour = "grey20") +
        ggplot2::scale_y_continuous(
          expand = ggplot2::expansion(mult = c(0, 0.15))
        ) +
        ggplot2::facet_wrap(~metrica, ncol = 1, scales = "free_y") +
        ggplot2::labs(x = "Edição", y = NULL) +
        ggplot2::theme_minimal(base_size = 14) +
        ggplot2::theme(legend.position = "none",
                       axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
    })
    
    campeoes_todos <- reactive({
      wc <- obter(worldcups)
      m <- obter(wcmatches)
      d <- data.frame(year = wc$year, campeao = wc$winner,
                      stringsAsFactors = FALSE)
      d$jogos_campeao <- mapply(function(ano, time) {
        sum(m$year == ano & (m$home_team == time | m$away_team == time))
      }, d$year, d$campeao)
      d$campeao_pt <- traduzir_selecao(d$campeao)
      d[order(d$year), ]
    })
    
    campeoes <- reactive({
      req(input$periodo)
      d <- campeoes_todos()
      d[d$year >= input$periodo[1] & d$year <= input$periodo[2], ]
    })
    
    output$grafico_campeao_ui <- renderUI({
      largura <- max(700, nrow(campeoes()) * 70)
      plotOutput(session$ns("grafico_campeao"), width = paste0(largura, "px"),
                 height = "380px")
    })
    
    output$grafico_campeao <- renderPlot({
      d <- campeoes()
      d$ano <- factor(paste(d$year, d$campeao_pt, sep = "\n"),
                      levels = paste(d$year, d$campeao_pt, sep = "\n"))
      
      g <- ggplot2::ggplot(d, ggplot2::aes(x = ano, y = jogos_campeao,
                                           group = 1))
      g +
        ggplot2::geom_col(width = 0.7, fill = "#2c7fb8") +
        ggplot2::geom_text(ggplot2::aes(label = jogos_campeao), vjust = -0.6,
                           size = 3.5, colour = "grey20") +
        ggplot2::scale_y_continuous(
          expand = ggplot2::expansion(mult = c(0, 0.15))
        ) +
        ggplot2::labs(x = "Edição e campeão", y = "Jogos disputados") +
        ggplot2::theme_minimal(base_size = 14) +
        ggplot2::theme(axis.text.x = ggplot2::element_text(size = 9))
    })
    
    tabela_completa <- reactive({
      d <- base()
      ch <- campeoes()
      ch <- ch[match(d$year, ch$year), ]
      data.frame(
        Edição = as.character(d$year),
        Sede = d$host,
        Seleções = d$teams,
        Jogos = d$games,
        Campeão = ch$campeao_pt,
        `Jogos do campeão` = ch$jogos_campeao,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    })
    
    output$tabela <- DT::renderDT({
      DT::datatable(
        tabela_completa(),
        rownames = FALSE, filter = "top",
        options = list(paging = FALSE, language = DT_PT)
      )
    })
  })
}
