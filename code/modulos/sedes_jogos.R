sedes_jogos_ui <- function(id) {
  ns <- NS(id)
  nav_panel(
    "Países, cidades sedes e Jogos",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 280,
        selectInput(
          ns("edicao_sede"),
          "Edição da Copa (Ano - País-Sede):",
          choices = c("Não selecionado" = "NAO_SELECIONADO"),
          selected = "NAO_SELECIONADO"
        ),
        uiOutput(ns("bandeiras_sede_ui")),
        hr(),
        p(strong("Filtrar por Cidade-Sede:"), class = "mb-1"),
        div(
          style = "max-height: 380px; overflow-y: auto;",
          radioButtons(
            ns("cidade_sede_filtro"),
            label = NULL,
            choices = c("Todas as cidades" = "TODAS"),
            selected = "TODAS"
          )
        )
      ),

      layout_columns(
        col_widths = c(3, 2, 2, 2, 3),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 1.00rem; font-weight: 500; opacity: 0.85;",
            "Público Total na edição da Copa"
          ),
          value = div(
            style = "text-align: center; width: 100%; font-size: 2.5rem; font-weight: 700; line-height: 1.15;",
            textOutput(ns("kpi_publico_edicao"))
          ),
          showcase = bs_icon("people-fill"),
          theme = "primary",
          max_height = "120px"
        ),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 1.0rem; font-weight: 500; opacity: 0.85;",
            "Total de Jogos"
          ),
          value = div(
            style = "text-align: center; width: 100%; font-size: 2.5rem; font-weight: 700; line-height: 1.15;",
            textOutput(ns("kpi_total_jogos"))
          ),
          theme = "secondary",
          max_height = "120px"
        ),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 1.0rem; font-weight: 500; opacity: 0.85;",
            "Total de Seleções"
          ),
          value = div(
            style = "text-align: center; width: 100%; font-size: 2.5rem; font-weight: 700; line-height: 1.15;",
            textOutput(ns("kpi_total_selecoes"))
          ),
          theme = "secondary",
          max_height = "120px"
        ),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 1.0rem; font-weight: 500; opacity: 0.85;",
            "Número de Sedes"
          ),
          value = div(
            style = "text-align: center; width: 100%; font-size: 2.5rem; font-weight: 700; line-height: 1.15;",
            textOutput(ns("kpi_num_sedes"))
          ),
          theme = "secondary",
          max_height = "120px"
        ),
        value_box(
          title = div(
            style = "text-align: center; width: 100%; font-size: 1.00rem; font-weight: 500; opacity: 0.85;",
            textOutput(ns("titulo_kpi_cidade"))
          ),
          value = div(
            style = "text-align: center; width: 100%; line-height: 1.0;",
            div(textOutput(ns("kpi_publico_cidade")), style = "font-size: 2.5rem; font-weight: 700;"),
            div(textOutput(ns("sub_kpi_cidade")), style = "font-size: 1.0rem; opacity: 0.85; margin-top: 2px;")
          ),
          showcase = bs_icon("geo-alt-fill"),
          theme = "info",
          max_height = "120px"
        )
      ),

      layout_columns(
        col_widths = breakpoints(sm = c(12, 12), lg = c(6, 6)),
        card(
          full_screen = TRUE,
          card_header("Mapa das cidades-sede"),
          card_body(
            style = "padding: 0; height: 460px;",
            plotOutput(ns("mapa_sedes"), height = "100%", width = "100%")
          )
        ),
        card(
          full_screen = TRUE,
          card_header("Jogos por cidade-sede"),
          card_body(
            style = "padding: 0.5rem; height: 460px;",
            plotOutput(ns("grafico_jogos_por_sede"), height = "100%",
                       click = ns("clique_jogos_por_sede"))
          ),
          card_footer("Clique em uma barra ou use o filtro lateral para selecionar a cidade.")
        )
      ),
      card(
        card_header("Partidas, fases e placares"),
        div(
          style = "max-height: 460px; overflow: auto;",
          tableOutput(ns("tabela_jogos_sede"))
        )
      )
    )
  )
}

sedes_jogos_server <- function(id, wc_df, m_df) {
  moduleServer(id, function(input, output, session) {
    # 1. Preparar opções do dropdown "Ano - País-Sede" + "Não selecionado"

    observe({
      req(nrow(wc_df) > 0)
      df_ord <- wc_df %>% arrange(desc(year))
      labels_pt <- paste0(df_ord$year, " - ", traduzir_pais_sede(df_ord$host))
      opcoes_edicao <- c(
        "Não selecionado" = "NAO_SELECIONADO",
        setNames(as.character(df_ord$year), labels_pt)
      )

      sel_atual <- if (!is.null(input$edicao_sede) && input$edicao_sede %in% opcoes_edicao) {
        input$edicao_sede
      } else {
        "NAO_SELECIONADO"
      }

      updateSelectInput(session, "edicao_sede", choices = opcoes_edicao, selected = sel_atual)
    })

    # 2. Bandeiras da(s) sede(s) — trata 2002 (Korea/Japan) e modo "Não selecionado"

    output$bandeiras_sede_ui <- renderUI({
      req(input$edicao_sede)
      if (identical(input$edicao_sede, "NAO_SELECIONADO")) {
        return(
          tags$div(
            class = "mt-2 small text-muted",
            "Exibindo mapa-múndi histórico de países-sede."
          )
        )
      }

      ano_sel <- as.numeric(input$edicao_sede)
      host_str <- wc_df$host[wc_df$year == ano_sel][1]
      req(!is.na(host_str), host_str != "")

      card(
        fill = FALSE,
        class = "mt-2 text-center",
        card_body(class = "p-3", bandeiras_pais_sede(host_str))
      )
    })

    # 3. Partidas da edição selecionada + atualização da lista clicável de cidades

    partidas_edicao <- reactive({
      req(input$edicao_sede)
      if (identical(input$edicao_sede, "NAO_SELECIONADO")) {
        return(m_df[0, , drop = FALSE])
      }
      m_df %>%
        filter(year == as.numeric(input$edicao_sede)) %>%
        mutate(city = trimws(city))
    })

    jogos_por_sede <- reactive({
      partidas_edicao() %>%
        filter(!is.na(city), nzchar(city)) %>%
        count(city, name = "jogos") %>%
        arrange(desc(jogos), city) %>%
        mutate(ordem = rev(row_number()))
    })

    cidade_selecionada <- reactiveVal("TODAS")

    observeEvent(partidas_edicao(), {
      cidades <- sort(jogos_por_sede()$city)
      cidade_selecionada("TODAS")
      updateRadioButtons(session, "cidade_sede_filtro",
                         choices = c("Todas as cidades" = "TODAS", setNames(cidades, cidades)),
                         selected = "TODAS")
    }, priority = 10)

    observeEvent(input$cidade_sede_filtro, {
      cidade <- input$cidade_sede_filtro
      if (cidade %in% c("TODAS", jogos_por_sede()$city)) cidade_selecionada(cidade)
    })

    observeEvent(input$clique_jogos_por_sede, {
      clique <- input$clique_jogos_por_sede
      if (length(clique$x) != 1L || length(clique$y) != 1L ||
          !is.finite(clique$x) || !is.finite(clique$y)) return()

      barras <- jogos_por_sede()
      barra <- barras[abs(barras$ordem - clique$y) <= 0.37, ]
      if (nrow(barra) != 1L || clique$x < 0 || clique$x > barra$jogos) return()

      cidade_selecionada(barra$city)
      updateRadioButtons(session, "cidade_sede_filtro", selected = barra$city)
    })

    output$grafico_jogos_por_sede <- renderPlot({
      barras <- jogos_por_sede()
      validate(need(nrow(barras) > 0, "Selecione uma edição para comparar as cidades-sede."))
      barras$destaque <- barras$city == cidade_selecionada()
      maximo <- max(barras$jogos)

      ggplot(barras, aes(x = jogos, y = ordem)) +
        geom_col(aes(fill = destaque), width = 0.74, orientation = "y") +
        geom_text(aes(label = jogos), nudge_x = 0.12, hjust = 0, size = 3.4,
                  colour = "#263746") +
        scale_fill_manual(values = c("FALSE" = "#3677A9", "TRUE" = "#BE3834"),
                          guide = "none") +
        scale_y_continuous(breaks = barras$ordem, labels = barras$city) +
        scale_x_continuous(breaks = seq(0, maximo, by = max(1, ceiling(maximo / 7))),
                           expand = expansion(add = c(0, 0.85))) +
        labs(x = "Número de jogos", y = NULL) +
        theme_minimal(base_size = 12) +
        theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank())
    }, alt = "Número de jogos por cidade-sede. Use o filtro lateral para selecionar uma cidade.")

    # 4. Indicadores da edição

    output$kpi_publico_edicao <- renderText({
      req(input$edicao_sede)
      if (identical(input$edicao_sede, "NAO_SELECIONADO")) return("—")
      pub <- wc_df$attendance[wc_df$year == as.numeric(input$edicao_sede)][1]
      if (is.na(pub)) return("—")
      format(pub, big.mark = ".", decimal.mark = ",")
    })

    output$kpi_total_jogos <- renderText({
      req(input$edicao_sede)
      if (identical(input$edicao_sede, "NAO_SELECIONADO")) return("—")
      row_ed <- wc_df[wc_df$year == as.numeric(input$edicao_sede), ][1, ]
      row_ed$games
    })

    output$kpi_total_selecoes <- renderText({
      req(input$edicao_sede)
      if (identical(input$edicao_sede, "NAO_SELECIONADO")) return("—")
      row_ed <- wc_df[wc_df$year == as.numeric(input$edicao_sede), ][1, ]
      row_ed$teams
    })

    output$kpi_num_sedes <- renderText({
      req(input$edicao_sede)
      if (identical(input$edicao_sede, "NAO_SELECIONADO")) return("—")
      n_distinct(partidas_edicao()$city, na.rm = TRUE)
    })

    # 5. KPI 2 (card azul): Nome da sede e número de jogos realizados na sede

    output$titulo_kpi_cidade <- renderText({
      req(input$edicao_sede, cidade_selecionada())
      if (identical(input$edicao_sede, "NAO_SELECIONADO")) return("Mapa-Múndi")
      if (cidade_selecionada() == "TODAS") "Todas as Sedes" else cidade_selecionada()
    })

    output$kpi_publico_cidade <- renderText({
      req(input$edicao_sede, cidade_selecionada())
      if (identical(input$edicao_sede, "NAO_SELECIONADO")) {
        return(length(unique(wc_df$year)))
      }
      df_ed <- partidas_edicao()
      if (cidade_selecionada() == "TODAS") {
        nrow(df_ed)
      } else {
        sum(df_ed$city == cidade_selecionada(), na.rm = TRUE)
      }
    })

    output$sub_kpi_cidade <- renderText({
      req(input$edicao_sede, cidade_selecionada())
      if (identical(input$edicao_sede, "NAO_SELECIONADO")) return("edições na base")
      if (cidade_selecionada() == "TODAS") "total de jogos na edição" else "jogos na sede"
    })

    # Helper: Ícone vetorial de pin (estilo mapa) com furo interno

    grob_pin_localizacao <- function(x_npc, y_npc, largura_npc = 0.032, altura_npc = 0.052,
                                     cor_pin = "#1e88e5", cor_borda = "#0d47a1", cor_furo = "#ffffff") {
      ang <- seq(0, 2 * pi, length.out = 60)
      cy <- y_npc + altura_npc * 0.22
      rx <- largura_npc * 0.48
      ry <- altura_npc * 0.28

      superior_x <- x_npc + rx * cos(ang[ang >= -0.15 & ang <= pi + 0.15])
      superior_y <- cy + ry * sin(ang[ang >= -0.15 & ang <= pi + 0.15])
      ponta_y <- y_npc - altura_npc * 0.48

      px <- c(superior_x, x_npc)
      py <- c(superior_y, ponta_y)

      furo_x <- x_npc + (rx * 0.42) * cos(ang)
      furo_y <- cy + (ry * 0.42) * sin(ang)

      grid::grobTree(
        grid::polygonGrob(
          x = grid::unit(px, "npc"),
          y = grid::unit(py, "npc"),
          gp = grid::gpar(fill = cor_pin, col = cor_borda, lwd = 1.3)
        ),
        grid::polygonGrob(
          x = grid::unit(furo_x, "npc"),
          y = grid::unit(furo_y, "npc"),
          gp = grid::gpar(fill = cor_furo, col = cor_borda, lwd = 1.0)
        )
      )
    }

    coords_para_npc <- function(x, y, xlim_v, ylim_v) {
      list(
        x = (x - xlim_v[1]) / (xlim_v[2] - xlim_v[1]),
        y = (y - ylim_v[1]) / (ylim_v[2] - ylim_v[1])
      )
    }

    # 6.Configuração dos mapas das sedes

    output$mapa_sedes <- renderPlot({
      req(input$edicao_sede)
      cor_agua <- "#b8dff8"
      cor_vizinho <- "#cfd6de"
      cor_borda <- "#64748b"
      cor_sede_dourado <- ggplot2::alpha("#eab308", 0.50)

      mapa_mundo <- map_data("world")

      mapear_regioes_host <- function(host_val) {
        h <- trimws(as.character(host_val))
        if (grepl("Korea", h, ignore.case = TRUE) && grepl("Japan", h, ignore.case = TRUE)) {
          return(c("South Korea", "Japan"))
        }
        switch(
          h,
          "USA" = "USA",
          "United States" = "USA",
          "England" = "UK",
          "UK" = "UK",
          "United Kingdom" = "UK",
          "Korea South" = "South Korea",
          "South Korea" = "South Korea",
          "Germany FR" = "Germany",
          "West Germany" = "Germany",
          "Germany" = "Germany",
          "Russia" = "Russia",
          "Soviet Union" = "Russia",
          "Brazil" = "Brazil",
          "Argentina" = "Argentina",
          "Uruguay" = "Uruguay",
          "Chile" = "Chile",
          "Mexico" = "Mexico",
          "Italy" = "Italy",
          "France" = "France",
          "Switzerland" = "Switzerland",
          "Sweden" = "Sweden",
          "Spain" = "Spain",
          "South Africa" = "South Africa",
          "Japan" = "Japan",
          h
        )
      }

      # --- MODO 1: "Não selecionado" -> Mapa-múndi com países-sede destacados e anos ---

      if (identical(input$edicao_sede, "NAO_SELECIONADO")) {
        df_validos <- wc_df[!is.na(wc_df$host) & nzchar(trimws(as.character(wc_df$host))), , drop = FALSE]

        linhas_sede <- list()
        idx_l <- 1L
        for (i in seq_len(nrow(df_validos))) {
          ano_i <- as.integer(df_validos$year[i])
          regs_i <- mapear_regioes_host(df_validos$host[i])
          for (r in regs_i) {
            r_limpo <- trimws(as.character(r))
            if (nzchar(r_limpo)) {
              linhas_sede[[idx_l]] <- data.frame(
                year = ano_i,
                regiao_mapa = r_limpo,
                stringsAsFactors = FALSE
              )
              idx_l <- idx_l + 1L
            }
          }
        }

        # Detecta altura real do plotOutput (maior quando expandido em full_screen)
        alt_px <- session$clientData[[paste0("output_", session$ns("mapa_sedes"), "_height")]]
        if (is.null(alt_px) || !is.numeric(alt_px) || alt_px <= 0) {
          alt_px <- 460
        }

        # Fator de escala: ~1.0 em 460px e sobe no modo expandido (ex.: ~1.6-1.8 em tela cheia)
        fator_exp <- max(1.0, min(2.0, alt_px / 460))
        tam_rotulo <- 3.1 * fator_exp
        tam_titulo <- 13 * fator_exp
        tam_ponto  <- 2.3 * fator_exp

        xlim_w <- c(-162, 172)
        ylim_w <- c(-54, 76)

        if (length(linhas_sede) == 0L) {
          return(
            ggplot() +
              geom_polygon(
                data = mapa_mundo,
                aes(x = long, y = lat, group = group),
                fill = cor_vizinho,
                color = cor_borda,
                linewidth = 0.25
              ) +
              coord_cartesian(xlim = xlim_w, ylim = ylim_w, expand = FALSE) +
              theme_void() +
              theme(
                panel.background = element_rect(fill = cor_agua, color = NA),
                plot.background = element_rect(fill = cor_agua, color = NA),
                plot.margin = margin(0, 0, 0, 0)
              )
          )
        }

        df_sedes_hist <- do.call(rbind, linhas_sede)
        regioes_unicas <- sort(unique(df_sedes_hist$regiao_mapa))

        sedes_resumo <- do.call(rbind, lapply(regioes_unicas, function(reg) {
          anos_reg <- sort(unique(df_sedes_hist$year[df_sedes_hist$regiao_mapa == reg]))
          nome_pt <- switch(
            reg,
            "USA" = "Estados Unidos",
            "UK" = "Reino Unido",
            "South Korea" = "Coreia do Sul",
            "Russia" = "Rússia",
            traduzir_pais_sede(reg)
          )
          data.frame(
            regiao_mapa = reg,
            nome_pt = nome_pt,
            anos = paste(anos_reg, collapse = ", "),
            rotulo_mapa = paste0(nome_pt, " (", paste(anos_reg, collapse = ", "), ")"),
            stringsAsFactors = FALSE
          )
        }))

        mapa_mundo_sede <- mapa_mundo[mapa_mundo$region %in% sedes_resumo$regiao_mapa, , drop = FALSE]

        offsets_rotulo <- list(
          "UK"           = c(dlon = -16, dlat =  10),
          "Sweden"       = c(dlon =   6, dlat =   9),
          "Germany"      = c(dlon =  16, dlat =  13),
          "Switzerland"  = c(dlon =  18, dlat =   2),
          "France"       = c(dlon = -18, dlat =  -2),
          "Italy"        = c(dlon =  16, dlat =  -9),
          "Spain"        = c(dlon = -18, dlat = -13),
          "Russia"       = c(dlon =   0, dlat =   4),
          "South Korea"  = c(dlon =  14, dlat =  -5),
          "Japan"        = c(dlon =  16, dlat =   6),
          "USA"          = c(dlon =  -4, dlat =   2),
          "Mexico"       = c(dlon = -10, dlat =  -6),
          "Brazil"       = c(dlon =  -4, dlat =   0),
          "Uruguay"      = c(dlon =  12, dlat =  -6),
          "Argentina"    = c(dlon = -12, dlat = -11),
          "Chile"        = c(dlon = -16, dlat =  -4),
          "South Africa" = c(dlon =   0, dlat =  -9)
        )

        centroides_sedes <- do.call(rbind, lapply(seq_len(nrow(sedes_resumo)), function(k) {
          reg_k <- sedes_resumo$regiao_mapa[k]
          sub_m <- mapa_mundo_sede[mapa_mundo_sede$region == reg_k, , drop = FALSE]
          if (nrow(sub_m) == 0L) return(NULL)
          lon_c <- mean(range(sub_m$long, na.rm = TRUE))
          lat_c <- mean(range(sub_m$lat, na.rm = TRUE))

          off <- offsets_rotulo[[reg_k]]
          if (is.null(off)) off <- c(dlon = 0, dlat = 0)

          data.frame(
            region = reg_k,
            long = lon_c,
            lat = lat_c,
            long_lbl = lon_c + off[["dlon"]],
            lat_lbl = lat_c + off[["dlat"]],
            rotulo_mapa = sedes_resumo$rotulo_mapa[k],
            stringsAsFactors = FALSE
          )
        }))

        g <- ggplot() +
          geom_polygon(
            data = mapa_mundo,
            aes(x = long, y = lat, group = group),
            fill = cor_vizinho,
            color = cor_borda,
            linewidth = 0.25
          )

        if (nrow(mapa_mundo_sede) > 0L) {
          g <- g + geom_polygon(
            data = mapa_mundo_sede,
            aes(x = long, y = lat, group = group),
            fill = cor_sede_dourado,
            color = "#9a6b00",
            linewidth = 0.45
          )
        }

        if (!is.null(centroides_sedes) && nrow(centroides_sedes) > 0L) {
          g <- g +
            geom_segment(
              data = centroides_sedes,
              aes(x = long, y = lat, xend = long_lbl, yend = lat_lbl),
              color = "#475569",
              linewidth = 0.4 * fator_exp
            ) +
            geom_point(
              data = centroides_sedes,
              aes(x = long, y = lat),
              color = "#b45309",
              size = tam_ponto
            ) +
            geom_label(
              data = centroides_sedes,
              aes(x = long_lbl, y = lat_lbl, label = rotulo_mapa),
              size = tam_rotulo,
              fontface = "bold",
              fill = "#ffffff",
              color = "#1e293b",
              label.padding = ggplot2::unit(0.14 * fator_exp, "lines"),
              alpha = 0.94
            )
        }

        return(
          g +
            coord_cartesian(xlim = xlim_w, ylim = ylim_w, expand = FALSE) +
            labs(
              title = "Países que já sediaram edições da Copa do Mundo e respectivos anos",
              x = NULL,
              y = NULL
            ) +
            theme_minimal(base_size = 11 * fator_exp) +
            theme(
              panel.background = element_rect(fill = cor_agua, color = NA),
              plot.background = element_rect(fill = cor_agua, color = NA),
              panel.grid = element_blank(),
              axis.text = element_blank(),
              axis.ticks = element_blank(),
              plot.title = element_text(
                face = "bold",
                size = tam_titulo,
                hjust = 0.5,
                margin = margin(t = 8 * fator_exp, b = 6 * fator_exp)
              ),
              plot.margin = margin(0, 0, 0, 0)
            )
        )
      }

      # --- MODO 2: Edição selecionada (países-sede em dourado alpha 0.50 + vizinhos em cinza) ---

      ano_sel <- as.numeric(input$edicao_sede)
      df_ed <- partidas_edicao()
      host_atual <- wc_df$host[wc_df$year == ano_sel][1]
      regioes_sede_ed <- mapear_regioes_host(host_atual)

      mapa_nomes_cidades <- c(
        "Ekaterinburg" = "Yekaterinburg",
        "Nizhny Novgorod" = "Nizhniy Novgorod",
        "Rostov-on-Don" = "Rostov-na-Donu",
        "Saint Petersburg" = "Saint Petersburg",
        "St. Petersburg" = "Saint Petersburg",
        "Rio De Janeiro" = "Rio de Janeiro",
        "Sao Paulo" = "Sao Paulo",
        "Brasilia" = "Brasilia",
        "Cuiaba" = "Cuiaba",
        "Foxborough" = "Boston",
        "East Rutherford" = "New York",
        "Pasadena" = "Los Angeles",
        "Pontiac" = "Detroit",
        "Saint-Denis" = "Paris",
        "Gelsenkirchen" = "Gelsenkirchen",
        "Kaiserslautern" = "Kaiserslautern"
      )

      # Coordenadas dos estádios nas sedes revisadas, com prioridade sobre o centro urbano.
      # Beira-Rio (A DEZ), Stanford Stadium (Olympedia), Royal Bafokeng e Arena Pernambuco.
      coords_estadios_auditados <- data.frame(
        city = c("Porto Alegre", "Stanford", "Phokeng", "São Lourenço da Mata"),
        long_estadio = c(-51.2361, -122.161111, 27.1607, -35.00833),
        lat_estadio = c(-30.0655, 37.434444, -25.5786, -8.04056),
        stringsAsFactors = FALSE
      )

      coords_fallback <- data.frame(
        city = c(
          "Moscow", "Saint Petersburg", "Kazan", "Sochi",
          "Nizhny Novgorod", "Volgograd", "Samara", "Rostov-on-Don",
          "Kaliningrad", "Saransk", "Ekaterinburg"
        ),
        long_fb = c(
          37.6173, 30.3351, 49.1064, 39.7303,
          44.0059, 44.5089, 50.1002, 39.7233,
          20.4522, 45.1749, 60.6057
        ),
        lat_fb = c(
          55.7558, 59.9343, 55.7887, 43.5855,
          56.2965, 48.7080, 53.1959, 47.2357,
          54.7104, 54.1838, 56.8389
        ),
        stringsAsFactors = FALSE
      )

      data("world.cities", package = "maps", envir = environment())
      paises_wc <- unique(c(regioes_sede_ed, "Korea South", "England", "Scotland", "Wales"))

      cidades_ed <- jogos_por_sede() %>%
        mutate(
          city_lookup = ifelse(city %in% names(mapa_nomes_cidades), mapa_nomes_cidades[city], city)
        ) %>%
        left_join(
          world.cities %>%
            filter(country.etc %in% paises_wc) %>%
            group_by(name) %>%
            slice_max(pop, n = 1, with_ties = FALSE) %>%
            ungroup() %>%
            select(name, long_wc = long, lat_wc = lat),
          by = c("city_lookup" = "name")
        ) %>%
        left_join(coords_fallback, by = "city") %>%
        left_join(coords_estadios_auditados, by = "city") %>%
        mutate(
          long = coalesce(long_estadio, long_wc, long_fb),
          lat = coalesce(lat_estadio, lat_wc, lat_fb)
        ) %>%
        filter(!is.na(lat), !is.na(long)) %>%
        mutate(
          destaque = ifelse(
            cidade_selecionada() != "TODAS" & city == cidade_selecionada(),
            "Selecionada", "Demais sedes"
          )
        )

      if (ano_sel == 2018) {
        xlim_val <- c(18.0, 64.0)
        ylim_val <- c(41.5, 62.5)
      } else if (ano_sel == 2002) {
        xlim_val <- c(124.0, 146.5)
        ylim_val <- c(31.0, 46.0)
      } else if (ano_sel == 1994) {
        xlim_val <- c(-126, -66)
        ylim_val <- c(24, 50)
      } else if (ano_sel == 1998 || ano_sel == 1938) {
        xlim_val <- c(-5.5, 9.8)
        ylim_val <- c(41.3, 51.3)
      } else if (ano_sel == 1982) {
        xlim_val <- c(-9.5, 4.5)
        ylim_val <- c(35.8, 44.0)
      } else {
        mapa_sede_temp <- mapa_mundo %>% filter(region %in% regioes_sede_ed)
        x_rng <- range(mapa_sede_temp$long, na.rm = TRUE)
        y_rng <- range(mapa_sede_temp$lat, na.rm = TRUE)
        dx <- max(diff(x_rng) * 0.15, 2.0)
        dy <- max(diff(y_rng) * 0.15, 2.0)
        xlim_val <- c(x_rng[1] - dx, x_rng[2] + dx)
        ylim_val <- c(y_rng[1] - dy, y_rng[2] + dy)
      }

      mapa_vizinhos <- mapa_mundo %>%
        filter(
          long >= xlim_val[1] - 5, long <= xlim_val[2] + 5,
          lat >= ylim_val[1] - 5, lat <= ylim_val[2] + 5,
          !(region %in% regioes_sede_ed)
        )

      mapa_sedes_pol <- mapa_mundo %>%
        filter(region %in% regioes_sede_ed)

      lat_ref <- mean(ylim_val)
      ratio_ed <- 1 / cos(lat_ref * pi / 180)

      p <- ggplot() +
        geom_polygon(
          data = mapa_vizinhos,
          aes(x = long, y = lat, group = group),
          fill = cor_vizinho,
          color = cor_borda,
          linewidth = 0.35
        ) +
        geom_polygon(
          data = mapa_sedes_pol,
          aes(x = long, y = lat, group = group),
          fill = cor_sede_dourado,
          color = "#9a6b00",
          linewidth = 0.55
        )

      if (nrow(cidades_ed) > 0) {
        for (i in seq_len(nrow(cidades_ed))) {
          eh_sel <- identical(cidades_ed$destaque[i], "Selecionada")
          npc <- coords_para_npc(cidades_ed$long[i], cidades_ed$lat[i], xlim_val, ylim_val)
          escala <- if (eh_sel) 1.35 else 1.0
          cor_p <- if (eh_sel) "#e53935" else "#2196f3"
          cor_b <- if (eh_sel) "#8e0000" else "#0d47a1"

          p <- p + annotation_custom(
            grob = grob_pin_localizacao(
              x_npc = npc$x,
              y_npc = npc$y,
              largura_npc = 0.032 * escala,
              altura_npc = 0.052 * escala,
              cor_pin = cor_p,
              cor_borda = cor_b,
              cor_furo = "#ffffff"
            ),
            xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf
          )
        }

        p <- p + geom_text_repel(
          data = cidades_ed,
          aes(
            x = long, y = lat, label = city,
            color = destaque,
            fontface = ifelse(destaque == "Selecionada", "bold", "plain")
          ),
          size = 3.6,
          box.padding = 0.4,
          point.padding = 0.3,
          segment.color = "#495057",
          segment.size = 0.35,
          max.overlaps = Inf
        ) +
          scale_color_manual(values = c("Selecionada" = "#c1121f", "Demais sedes" = "#0b3c5d"))
      }

      p +
        coord_fixed(ratio = ratio_ed, xlim = xlim_val, ylim = ylim_val) +
        theme_void() +
        theme(
          legend.position = "none",
          panel.background = element_rect(fill = cor_agua, color = NA)
        )
    })

    # 7. Tabela de jogos: seleções em português, sem coluna de público e células centralizadas

    output$tabela_jogos_sede <- renderTable({
      req(input$edicao_sede, cidade_selecionada())
      if (identical(input$edicao_sede, "NAO_SELECIONADO")) {
        return(
          data.frame(
            Aviso = "Selecione uma edição da Copa no filtro lateral para visualizar as partidas.",
            check.names = FALSE
          )
        )
      }

      df_tab <- partidas_edicao()

      if (cidade_selecionada() != "TODAS") {
        df_tab <- df_tab %>% filter(city == cidade_selecionada())
      }
      if ("date" %in% names(df_tab)) {
        df_tab <- df_tab %>% arrange(date)
      }

      tem_win_cond <- "win_conditions" %in% names(df_tab)
      fase_pt <- traduzir_fase(df_tab$stage)
      home_pt <- traduzir_selecao(df_tab$home_team)
      away_pt <- traduzir_selecao(df_tab$away_team)
      cond_pt <- if (tem_win_cond) traduzir_condicao_vitoria(df_tab$win_conditions) else rep("", nrow(df_tab))

      placar_col <- ifelse(
        !is.na(cond_pt) & cond_pt != "",
        paste0(df_tab$home_score, " - ", df_tab$away_score, " (", cond_pt, ")"),
        paste0(df_tab$home_score, " - ", df_tab$away_score)
      )

      data.frame(
        Fase = fase_pt,
        Partida = paste(home_pt, "x", away_pt),
        Placar = placar_col,
        Sede = df_tab$city,
        check.names = FALSE
      )
    }, striped = TRUE, hover = TRUE, spacing = "xs", align = "c", width = "100%")
  })
}
