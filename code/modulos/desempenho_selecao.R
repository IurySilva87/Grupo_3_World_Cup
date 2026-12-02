desempenho_selecao_ui <- function(id, m_df) {
  ns <- NS(id)
  selecoes_originais <- sort(unique(c(m_df$home_team, m_df$away_team)))
  selecoes_pt <- traduzir_selecao(selecoes_originais)
  choices_selecao <- setNames(selecoes_originais, selecoes_pt)
  nav_panel(
    title = "Desempenho por seleção",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 270,
        selectInput(
          inputId = ns("selecao_escolhida"),
          label = "Selecione a seleção:",
          choices = choices_selecao,
          selected = if ("Brazil" %in% selecoes_originais) "Brazil" else selecoes_originais[1]
        ),
        card(
          fill = FALSE,
          class = "mt-2 text-center",
          card_body(
            style = "padding: 0.9rem;",
            uiOutput(ns("bandeira_selecao_ui"))
          )
        )
      ),
      tags$style(HTML("
        .resumo-desempenho {
          display: grid; grid-template-columns: repeat(5, minmax(0, 1fr)); gap: 0.75rem;
        }
        .resumo-desempenho .bslib-value-box > .card-body {
          overflow: visible; padding: 0;
        }
        .resumo-desempenho .value-box-area {
          align-items: center; justify-content: center; text-align: center;
          padding: 0.65rem 0.4rem; min-height: 90px;
        }
        .resumo-desempenho .value-box-title { margin-bottom: 0.2rem; }
        @media (max-width: 860px) {
          .resumo-desempenho { grid-template-columns: repeat(3, minmax(0, 1fr)); }
        }
        @media (max-width: 520px) {
          .resumo-desempenho { grid-template-columns: repeat(2, minmax(0, 1fr)); }
        }
      ")),
      div(
        class = "resumo-desempenho",
        value_box("Participações", textOutput(ns("total_participacoes_box")),
                  theme = "primary", fill = FALSE),
        value_box("Partidas", textOutput(ns("total_partidas_box")),
                  theme = "secondary", fill = FALSE),
        value_box("Gols marcados", textOutput(ns("total_gols_pro_box")),
                  theme = "success", fill = FALSE),
        value_box("Gols sofridos", textOutput(ns("total_gols_contra_box")),
                  theme = "secondary", fill = FALSE),
        value_box("Saldo de gols", textOutput(ns("saldo_gols_box")),
                  theme = "info", fill = FALSE)
      ),
      card(
        fill = FALSE,
        full_screen = TRUE,
        card_header("Desempenho por edição"),
        card_body(
          class = "tabela-desempenho",
          role = "region",
          `aria-label` = "Histórico por edição",
          tabindex = 0,
          style = "max-height: 214px; overflow: auto; scrollbar-gutter: stable; font-variant-numeric: tabular-nums;",
          tags$style(HTML("
            .tabela-desempenho table { white-space: nowrap; }
            .tabela-desempenho thead th {
              position: sticky; top: 0; z-index: 1;
              background-color: var(--bs-body-bg, #fff);
            }
          ")),
          tableOutput(ns("tabela_desempenho"))
        ),
        card_footer(
          textOutput(ns("total_edicoes_tabela"), inline = TRUE),
          " * Colocação estimada a partir da 5ª posição."
        )
      ),
      card(
        fill = FALSE,
        full_screen = TRUE,
        card_header("Jogos disputados e colocação por edição da Copa"),
        card_body(
          style = "padding: 0.85rem;",
          div(class = "overflow-auto", uiOutput(ns("painel_grafico_desempenho")))
        )
      )
    )
  )
}

desempenho_selecao_server <- function(id, wc_df, m_df, pasta_bandeiras = file.path("www", "bandeiras")) {
  calcular_desempenho <- function(selecao) {
    sub_m <- m_df[(m_df$home_team == selecao) | (m_df$away_team == selecao), , drop = FALSE]
    partidas <- nrow(sub_m)
    vitorias <- sum(sub_m$winning_team == selecao, na.rm = TRUE)
    derrotas <- sum(sub_m$losing_team == selecao, na.rm = TRUE)
    empates <- sum(sub_m$outcome == "D", na.rm = TRUE)

    gols_pro <- sum(ifelse(sub_m$home_team == selecao, sub_m$home_score, sub_m$away_score), na.rm = TRUE)
    gols_contra <- sum(ifelse(sub_m$home_team == selecao, sub_m$away_score, sub_m$home_score), na.rm = TRUE)

    anos_jogados <- unique(sub_m$year)
    anos_top4 <- wc_df$year[
      wc_df$winner == selecao | wc_df$second == selecao |
        wc_df$third == selecao | wc_df$fourth == selecao
    ]
    total_participacoes <- length(unique(c(anos_jogados, anos_top4)))

    data.frame(
      "Seleção" = traduzir_selecao(selecao),
      "Participações" = as.integer(total_participacoes),
      "Partidas" = as.integer(partidas),
      "Vitórias" = as.integer(vitorias),
      "Empates" = as.integer(empates),
      "Derrotas" = as.integer(derrotas),
      "Gols pró" = as.integer(gols_pro),
      "Gols contra" = as.integer(gols_contra),
      "Saldo de gols" = as.integer(gols_pro - gols_contra),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }

  moduleServer(id, function(input, output, session) {
    resumo_sel <- reactive({
      req(input$selecao_escolhida)
      calcular_desempenho(input$selecao_escolhida)
    })

    output$total_participacoes_box <- renderText({
      resumo_sel()[["Participações"]][1]
    })

    output$total_partidas_box <- renderText(resumo_sel()[["Partidas"]][1])
    output$total_gols_pro_box <- renderText(resumo_sel()[["Gols pró"]][1])
    output$total_gols_contra_box <- renderText(resumo_sel()[["Gols contra"]][1])
    output$saldo_gols_box <- renderText(sprintf("%+d", resumo_sel()[["Saldo de gols"]][1]))

    output$total_edicoes_tabela <- renderText({
      n_edicoes <- sum(historico_edicoes()$jogos > 0)
      paste0(
        n_edicoes, if (n_edicoes == 1L) " participação." else " participações.",
        if (n_edicoes > 5L) " Role a tabela para consultar as edições anteriores."
      )
    })

    output$tabela_desempenho <- renderTable({
      dados <- historico_edicoes()
      dados <- dados[dados$jogos > 0, ]
      dados <- dados[order(dados$ano, decreasing = TRUE), ]
      data.frame(
        "Edição" = dados$ano,
        "Colocação" = dados$rotulo_pos,
        "Jogos" = dados$jogos,
        "Vitórias" = dados$vitorias,
        "Empates" = dados$empates,
        "Derrotas" = dados$derrotas,
        "Gols marcados" = dados$gols_pro,
        "Gols sofridos" = dados$gols_contra,
        "Saldo de gols" = dados$gols_pro - dados$gols_contra,
        check.names = FALSE
      )
    }, striped = TRUE, hover = TRUE, align = "ccccccccc", digits = 0, width = "100%")

    output$bandeira_selecao_ui <- renderUI({
      req(input$selecao_escolhida)
      sel <- input$selecao_escolhida
      nome_pt <- traduzir_selecao(sel)
      arquivo <- arquivo_bandeira_local(sel)
      url_img <- if (!is.null(arquivo)) paste0("copas-bandeiras/retangulares/", arquivo)

      if (!is.null(url_img)) {
        tagList(
          tags$div(
            class = "small text-muted mb-2",
            "Bandeira da seleção"
          ),
          tags$img(
            src = url_img,
            alt = paste("Bandeira de", nome_pt),
            style = "display: block; margin: 0 auto; width: 120px; max-width: 100%; height: auto; border-radius: 6px; border: 1px solid #dee2e6; box-shadow: 0 2px 6px rgba(0,0,0,0.08);"
          ),
          tags$div(
            class = "fw-semibold mt-2",
            nome_pt
          )
        )
      } else {
        tagList(
          tags$div(
            class = "small text-muted mb-1",
            "Seleção histórica"
          ),
          tags$div(
            class = "fw-semibold",
            nome_pt
          ),
          tags$div(
            class = "small text-muted mt-1",
            "Bandeira oficial atual não mapeada"
          )
        )
      }
    })

    posicao_selecao_edicao <- function(selecao, ano) {
      linha_wc <- wc_df[wc_df$year == ano, , drop = FALSE]
      if (nrow(linha_wc) > 0) {
        if (identical(linha_wc$winner[1], selecao)) return(1L)
        if (identical(linha_wc$second[1], selecao)) return(2L)
        if (identical(linha_wc$third[1], selecao)) return(3L)
        if (identical(linha_wc$fourth[1], selecao)) return(4L)
      }

      sub_ano <- m_df[m_df$year == ano, , drop = FALSE]
      if (nrow(sub_ano) == 0) return(NA_integer_)

      times <- unique(c(sub_ano$home_team, sub_ano$away_team))
      times <- times[!is.na(times) & nzchar(times)]
      if (!(selecao %in% times)) return(NA_integer_)

      metricas <- lapply(times, function(tm) {
        jogos_tm <- sub_ano[(sub_ano$home_team == tm) | (sub_ano$away_team == tm), , drop = FALSE]
        n_j <- nrow(jogos_tm)
        vit <- sum(jogos_tm$winning_team == tm, na.rm = TRUE)
        emp <- sum(jogos_tm$outcome == "D", na.rm = TRUE)
        pts <- vit * 3L + emp
        gp <- sum(ifelse(jogos_tm$home_team == tm, jogos_tm$home_score, jogos_tm$away_score), na.rm = TRUE)
        gc <- sum(ifelse(jogos_tm$home_team == tm, jogos_tm$away_score, jogos_tm$home_score), na.rm = TRUE)
        sg <- gp - gc

        podio_fixo <- NA_integer_
        if (nrow(linha_wc) > 0) {
          if (identical(linha_wc$winner[1], tm)) podio_fixo <- 1L
          else if (identical(linha_wc$second[1], tm)) podio_fixo <- 2L
          else if (identical(linha_wc$third[1], tm)) podio_fixo <- 3L
          else if (identical(linha_wc$fourth[1], tm)) podio_fixo <- 4L
        }

        data.frame(
          time = tm,
          podio_fixo = podio_fixo,
          n_jogos = n_j,
          pts = pts,
          sg = sg,
          gp = gp,
          stringsAsFactors = FALSE
        )
      })

      df_tab <- do.call(rbind, metricas)
      df_tab <- df_tab[order(
        ifelse(is.na(df_tab$podio_fixo), 999L, df_tab$podio_fixo),
        -df_tab$n_jogos,
        -df_tab$pts,
        -df_tab$sg,
        -df_tab$gp,
        df_tab$time
      ), , drop = FALSE]

      idx <- which(df_tab$time == selecao)
      if (length(idx) == 0) return(NA_integer_)
      as.integer(idx[1])
    }

    obter_grob_bandeira <- function(arquivo, diametro_pt) {
      if (is.null(arquivo)) return(NULL)
      caminho <- file.path(pasta_bandeiras, "circulares", arquivo)
      if (!file.exists(caminho)) return(NULL)

      img <- magick::image_read(caminho)
      diametro <- grid::unit(diametro_pt, "pt")
      grid::rasterGrob(as.raster(img), width = diametro, height = diametro, interpolate = TRUE)
    }

    historico_edicoes <- reactive({
      req(input$selecao_escolhida)
      sel <- input$selecao_escolhida
      anos_copa <- sort(unique(wc_df$year))
      partidas_sel <- m_df[m_df$home_team == sel | m_df$away_team == sel, , drop = FALSE]

      do.call(rbind, lapply(anos_copa, function(ano) {
        jogos <- partidas_sel[partidas_sel$year == ano, , drop = FALSE]
        participou <- nrow(jogos) > 0L
        posicao <- if (participou) posicao_selecao_edicao(sel, ano) else NA_integer_
        lado_casa <- jogos$home_team == sel
        data.frame(
          ano = ano,
          jogos = nrow(jogos),
          rotulo_pos = if (is.na(posicao)) NA_character_ else paste0(posicao, "º", if (posicao > 4L) "*"),
          vitorias = sum(jogos$winning_team == sel, na.rm = TRUE),
          empates = sum(jogos$outcome == "D", na.rm = TRUE),
          derrotas = sum(jogos$losing_team == sel, na.rm = TRUE),
          gols_pro = sum(ifelse(lado_casa, jogos$home_score, jogos$away_score), na.rm = TRUE),
          gols_contra = sum(ifelse(lado_casa, jogos$away_score, jogos$home_score), na.rm = TRUE)
        )
      }))
    })

    participacoes <- reactive({
      dados <- historico_edicoes()
      dados[dados$jogos > 0, , drop = FALSE]
    })

    output$painel_grafico_desempenho <- renderUI({
      largura_minima <- 96L + 42L * nrow(participacoes())
      div(
        style = sprintf("min-width: %dpx;", largura_minima),
        plotOutput(session$ns("grafico_desempenho_edicoes"), height = "345px")
      )
    })

    grafico_desempenho <- reactive({
      sel <- req(input$selecao_escolhida)
      dados <- participacoes()
      req(nrow(dados) > 0L)
      dados$ano_fator <- factor(dados$ano)
      max_y <- max(dados$jogos)
      limite_sup_y <- max_y + 1.15
      diametro <- if (nrow(dados) > 12L) 23 else 30
      deslocamento <- limite_sup_y * if (nrow(dados) > 12L) 0.075 else 0.09

      p <- ggplot(dados, aes(x = ano_fator, y = jogos))
      bandeira <- obter_grob_bandeira(arquivo_bandeira_local(sel), diametro)
      if (is.null(bandeira)) {
        p <- p + geom_point(size = 4, color = "#155885")
      } else {
        for (i in seq_len(nrow(dados))) {
          y <- dados$jogos[i]
          p <- p + annotation_custom(bandeira, xmin = i - 0.35, xmax = i + 0.35,
                                     ymin = y - 0.4, ymax = y + 0.4)
        }
      }

      p +
        geom_text(aes(y = jogos + deslocamento, label = rotulo_pos),
                  fontface = "bold", size = 3.8, color = "#1e293b", vjust = 0, na.rm = TRUE) +
        scale_x_discrete(expand = expansion(add = 0.6)) +
        scale_y_continuous(breaks = seq(0, max_y, by = 1), limits = c(0, limite_sup_y),
                           expand = expansion(mult = c(0, 0.02))) +
        labs(x = "Edição da Copa", y = "Jogos disputados") +
        theme_minimal(base_size = 14) +
        theme(
          panel.grid.major.x = element_blank(),
          panel.grid.minor = element_blank(),
          axis.text.x = element_text(angle = 0, size = 13, color = "#24384a"),
          axis.text.y = element_text(size = 12, color = "#24384a"),
          plot.margin = margin(10, 14, 8, 9)
        )
    })

    output$grafico_desempenho_edicoes <- renderPlot(
      grafico_desempenho(),
      alt = "Jogos disputados e colocação em cada Copa de que a seleção participou."
    )
  })
}
