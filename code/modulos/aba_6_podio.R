# Campeões e finais das Copas do Mundo

# Agrupa Alemanha Ocidental com Alemanha e unifica as grafias dos EUA.
a6_padronizar <- function(x) {
  dplyr::recode(x, "West Germany" = "Germany", "United States" = "USA")
}

# Cores das colocações
a6_cores_podio  <- c("#D4AF37", "#C0C0C0", "#CD7F32", "#7B4A2D")
a6_nomes_podio  <- c("1º lugar (campeão)", "2º lugar (vice)",
                     "3º lugar", "4º lugar")
# Versões claras das mesmas cores (fundo das células da tabela)
a6_cores_claras <- c("#F6E7A8", "#E6E6E6", "#EBC39C", "#D9BFAE")

preparar_podio_copas <- function(wc_df, m_df) {
  copas <- wc_df |>
    mutate(across(c(winner, second, third, fourth), a6_padronizar))

  partidas <- m_df |>
    mutate(across(c(home_team, away_team), a6_padronizar),
           win_conditions = coalesce(win_conditions, ""))

  top4 <- copas |>
    select(year, winner, second, third, fourth) |>
    tidyr::pivot_longer(-year, names_to = "pos_nome", values_to = "team") |>
    mutate(pos_top = match(pos_nome, c("winner", "second", "third", "fourth")))

  # A base informa a posição exata até o 4º lugar. O código 5 agrupa as demais.
  colocacoes <- bind_rows(
    select(partidas, year, team = home_team),
    select(partidas, year, team = away_team)
  ) |>
    distinct(year, team) |>
    left_join(select(top4, year, team, pos_top), by = c("year", "team")) |>
    transmute(year, team, colocacao = coalesce(pos_top, 5L))

  sedes <- copas |>
    select(year, host) |>
    mutate(team = lapply(host, partes_pais_sede)) |>
    tidyr::unnest_longer(team) |>
    transmute(year, team = a6_padronizar(team))

  fora <- colocacoes |>
    filter(team %in% sedes$team) |>
    anti_join(sedes, by = c("year", "team")) |>
    group_by(team) |>
    summarise(melhor_fora = min(colocacao), top4_fora = sum(colocacao <= 4),
              n_fora = n(), .groups = "drop")

  anfitrioes <- sedes |>
    left_join(select(colocacoes, year, team, pos_casa = colocacao),
              by = c("year", "team")) |>
    left_join(fora, by = "team") |>
    mutate(rotulo = paste0(year, " · ", traduzir_selecao(team))) |>
    arrange(year, team)

  list(copas = copas, partidas = partidas, top4 = top4,
       colocacoes = colocacoes, anfitrioes = anfitrioes)
}

a6_texto_pos <- function(p) {
  ifelse(is.na(p), "-", ifelse(p <= 4, paste0(p, "º"), "Fora do top 4"))
}

a6_opcoes_edicao <- function(copas) {
  todas <- c("Todas as edições do período" = "todas")
  if (!nrow(copas)) return(todas)

  copas <- arrange(copas, desc(year))
  rotulos <- paste(copas$year, "-", traduzir_pais_sede(copas$host, " e "))
  c(todas, setNames(as.character(copas$year), rotulos))
}

# -----------------------------------------------------------------------------
# 5. AUXILIARES
# -----------------------------------------------------------------------------
# Placar da final (ou do jogo decisivo do quadrangular de 1950)
a6_info_final <- function(ano, a6_copas, a6_partidas) {
  campeao <- a6_copas$winner[a6_copas$year == ano]
  vice    <- a6_copas$second[a6_copas$year == ano]
  f <- a6_partidas |> filter(year == ano, stage == "Final")
  if (ano == 1950) {
    f <- a6_partidas |>
      filter(year == 1950, stage == "Final Round",
             home_team %in% c(campeao, vice), away_team %in% c(campeao, vice))
  }
  f <- f[1, ]
  g_camp <- if (f$home_team == campeao) f$home_score else f$away_score
  g_vice <- if (f$home_team == campeao) f$away_score else f$home_score
  cond <- f$win_conditions
  extra <- if (grepl("penalties", cond)) {
    paste0("Pênaltis: ", sub(".*\\((.*)\\).*", "\\1", cond))
  } else if (grepl("AET", cond)) {
    "Após prorrogação"
  } else {
    "No tempo normal"
  }
  if (ano == 1950) extra <- "Jogo decisivo do quadrangular final"
  list(placar = paste0(g_camp, " x ", g_vice),
       detalhe = paste0(traduzir_selecao(campeao), " x ", traduzir_selecao(vice), " · ", extra))
}

# Tradução da tabela DT
a6_dt_pt <- list(
  sEmptyTable = "Nenhum registro encontrado",
  sInfo = "Mostrando de _START_ até _END_ de _TOTAL_ registros",
  sInfoEmpty = "Mostrando 0 até 0 de 0 registros",
  sInfoFiltered = "(filtrado de _MAX_ registros)",
  sLengthMenu = "Exibir _MENU_ resultados por página",
  sLoadingRecords = "Carregando...", sProcessing = "Processando...",
  sZeroRecords = "Nenhum registro encontrado",
  sSearch = "Pesquisar", searchPlaceholder = "Buscar registros",
  oPaginate = list(sNext = "Próximo", sPrevious = "Anterior",
                   sFirst = "Primeiro", sLast = "Último")
)

# Caixa de valor com título, valor e subtítulo dinâmicos
a6_caixa <- function(k, tema) {
  value_box(
    title = textOutput(paste0("a6_vb", k, "_tit"), inline = TRUE),
    value = textOutput(paste0("a6_vb", k, "_val"), inline = TRUE),
    tags$small(textOutput(paste0("a6_vb", k, "_sub"), inline = TRUE)),
    theme = tema, class = "a6-vb", fill = FALSE
  )
}

# =============================================================================
# 6. INTERFACE (UI)
# =============================================================================
aba6_ui <- function(wc_df) {
  anos <- range(wc_df$year)
  nav_panel(
    title = "Campeões e finais",
    tags$style(HTML("
      .a6-vb .value-box-area { align-items: center; text-align: center;
                               padding: .8rem .5rem; }
      .a6-vb .value-box-value { font-size: 1.7rem; line-height: 1.15; }
      .a6-vb .value-box-title { font-size: 1rem; }
      .a6-bandeira img { width: 120px; border-radius: 4px;
                         box-shadow: 0 1px 4px rgba(0,0,0,.25); margin: 4px; }
      .a6-nota { color: #6c757d; font-size: .9rem; }
    ")),
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 260,
        sliderInput("a6_periodo", "Período:",
                    min = anos[1], max = anos[2], value = anos,
                    step = 4, sep = ""),
        selectInput("a6_edicao", "Edição da Copa (Ano - País-Sede):",
                    choices = a6_opcoes_edicao(wc_df),
                    selected = "todas"),
        card(
          class = "text-center",
          card_body(
            tags$small(class = "text-muted",
                       textOutput("a6_band_tit", inline = TRUE)),
            div(class = "a6-bandeira", uiOutput("a6_bandeira")),
            tags$b(textOutput("a6_band_nome", inline = TRUE))
          )
        )
      ),

      # Caixas de valor
      layout_column_wrap(
        width = 1/5, fill = FALSE,
        a6_caixa(1, "primary"), a6_caixa(2, "secondary"),
        a6_caixa(3, "success"), a6_caixa(4, "secondary"),
        a6_caixa(5, "info")
      ),

      # Os dois gráficos lado a lado
      layout_columns(
        col_widths = c(6, 6), fill = FALSE,
        card(
          full_screen = TRUE,
          card_header("Pódios por seleção (1º ao 4º lugar)"),
          card_body(plotly::plotlyOutput("a6_graf_podio", height = "560px")),
          card_footer(textOutput("a6_rodape_podio"))
        ),
        card(
          full_screen = TRUE,
          card_header("Fator casa: desempenho dos anfitriões"),
          card_body(
            tags$details(
              tags$summary("Como ler este gráfico?"),
              p(class = "a6-nota",
                "Cada linha é um país-sede. O ponto colorido é a colocação",
                "dele na Copa que sediou (dourado = campeão, prateado = vice,",
                "bronze = 3º, marrom = 4º, verde = fora do top 4). O círculo",
                "branco é a melhor colocação do mesmo país nas Copas que",
                "disputou fora de casa (1930-2018). Quanto mais à direita,",
                "melhor. As planilhas só trazem as colocações do 1º ao 4º",
                "lugar; as demais aparecem como \"Fora do top 4\".")
            ),
            plotly::plotlyOutput("a6_graf_casa", height = "520px")
          ),
          card_footer(textOutput("a6_rodape_casa"))
        )
      ),

      # Tabela
      card(
        card_header("Ranking histórico"),
        card_body(DT::DTOutput("a6_tabela")),
        card_footer(
          class = "a6-nota",
          "Copas e colocações consideram apenas o período selecionado.",
          "As planilhas só informam as colocações do 1º ao 4º lugar.",
          "Alemanha inclui a Alemanha Ocidental."
        )
      )
    )
  )
}

# =============================================================================
# 7. SERVIDOR
# =============================================================================
aba6_server <- function(input, output, session, dados) {
  a6_copas <- dados$copas
  a6_partidas <- dados$partidas
  a6_top4 <- dados$top4
  a6_anfitrioes <- dados$anfitrioes
  a6_colocacoes <- dados$colocacoes

  a6_copas_per <- reactive({
    req(input$a6_periodo)
    filter(a6_copas, between(year, input$a6_periodo[1], input$a6_periodo[2]))
  })

  a6_copas_validas <- reactive({
    copas <- a6_copas_per()
    validate(need(nrow(copas) > 0, "Não houve Copa no período selecionado."))
    copas
  })

  # Trata uma edição fora do período como "todas", inclusive antes da atualização da UI.
  a6_ed <- reactive({
    ano <- suppressWarnings(as.integer(input$a6_edicao))
    if (length(ano) == 1L && ano %in% a6_copas_per()$year) ano else NA_integer_
  })

  observeEvent(input$a6_periodo, {
    ano <- a6_ed()
    updateSelectInput(session, "a6_edicao", choices = a6_opcoes_edicao(a6_copas_per()),
                      selected = if (is.na(ano)) "todas" else as.character(ano))
  })

  # ---- Caixas de valor ------------------------------------------------------
  a6_caixas <- reactive({
    cp  <- a6_copas_validas()
    ano <- a6_ed()

    if (is.na(ano)) {
      # Resumo do período
      tit <- cp |> count(winner, name = "n") |> filter(n == max(n))
      maior <- if (nrow(tit) <= 2) paste(traduzir_selecao(tit$winner), collapse = " e ")
      else paste(nrow(tit), "empatadas")
      casa_camp <- a6_anfitrioes |>
        filter(year %in% cp$year, pos_casa == 1) |> nrow()
      finais <- a6_partidas |> filter(stage == "Final", year %in% cp$year)
      prorrog <- sum(finais$win_conditions != "")
      list(
        list(tit = "Maior campeão", val = maior,
             sub = paste0(max(tit$n), ifelse(max(tit$n) == 1, " título", " títulos"))),
        list(tit = "Seleções campeãs", val = n_distinct(cp$winner),
             sub = "diferentes no período"),
        list(tit = "Anfitriões campeões", val = casa_camp,
             sub = paste("em", nrow(cp), "edições")),
        list(tit = "Edições no período", val = nrow(cp),
             sub = paste(min(cp$year), "a", max(cp$year))),
        list(tit = "Finais além dos 90 min", val = prorrog,
             sub = paste("de", nrow(finais), "finais (prorrogação ou pênaltis)"))
      )
    } else {
      # Detalhes da edição escolhida
      cp1 <- a6_copas |> filter(year == ano)
      fin <- a6_info_final(ano, a6_copas, a6_partidas)
      sede <- paste(ano, "-", traduzir_pais_sede(cp1$host, " e "))
      list(
        list(tit = "Campeão", val = traduzir_selecao(cp1$winner), sub = sede),
        list(tit = "Vice-campeão", val = traduzir_selecao(cp1$second), sub = ""),
        list(tit = "3º lugar", val = traduzir_selecao(cp1$third), sub = ""),
        list(tit = "4º lugar", val = traduzir_selecao(cp1$fourth), sub = ""),
        list(tit = if (ano == 1950) "Decisão" else "Placar da final",
             val = fin$placar, sub = fin$detalhe)
      )
    }
  })

  for (i in 1:5) local({
    k <- i
    output[[paste0("a6_vb", k, "_tit")]] <- renderText(a6_caixas()[[k]]$tit)
    output[[paste0("a6_vb", k, "_val")]] <- renderText(a6_caixas()[[k]]$val)
    output[[paste0("a6_vb", k, "_sub")]] <- renderText(a6_caixas()[[k]]$sub)
  })

  # ---- Bandeira na barra lateral -------------------------------------------
  a6_times_bandeira <- reactive({
    ano <- a6_ed()
    if (is.na(ano)) {
      a6_copas_validas() |> count(winner) |> filter(n == max(n)) |> pull(winner)
    } else {
      a6_copas$winner[a6_copas$year == ano]
    }
  })

  output$a6_band_tit <- renderText({
    if (is.na(a6_ed())) "Maior campeão do período" else "Campeão da edição"
  })
  output$a6_band_nome <- renderText({
    paste(traduzir_selecao(a6_times_bandeira()), collapse = ", ")
  })
  output$a6_bandeira <- renderUI({
    times <- a6_times_bandeira()
    lapply(times, function(t) {
      arquivo <- arquivo_bandeira_local(t)
      if (is.null(arquivo)) return(NULL)
      nome <- traduzir_selecao(t)
      tags$img(src = paste0("copas-bandeiras/retangulares/", arquivo),
               alt = nome, title = nome)
    })
  })

  # ---- Gráfico 1: barras empilhadas ----------------------------------------
  a6_dados_podio <- reactive({
    anos <- a6_copas_validas()$year
    a6_top4 |>
      filter(year %in% anos) |>
      group_by(team, pos_top) |>
      summarise(n = n(), anos = paste(sort(year), collapse = ", "),
                .groups = "drop") |>
      tidyr::complete(team, pos_top = 1:4, fill = list(n = 0L, anos = "")) |>
      mutate(selecao = traduzir_selecao(team))
  })

  output$a6_graf_podio <- plotly::renderPlotly({
    d <- a6_dados_podio()
    ano <- a6_ed()

    # Ordem: mais títulos, depois mais vices, mais 3º e mais 4º lugares
    ordem <- d |>
      select(selecao, pos_top, n) |>
      tidyr::pivot_wider(names_from = pos_top, values_from = n, names_prefix = "p") |>
      arrange(desc(p1), desc(p2), desc(p3), desc(p4), selecao) |>
      pull(selecao)

    # Destaque: se uma edição foi escolhida, as outras seleções ficam claras
    destaque <- if (is.na(ano)) unique(d$team)
    else a6_top4$team[a6_top4$year == ano]
    d <- d |> mutate(opac = ifelse(team %in% destaque, 1, 0.25),
                     hover = paste0("<b>", selecao, "</b><br>",
                                    a6_nomes_podio[pos_top], ": ", n,
                                    ifelse(anos != "", paste0("<br>Anos: ", anos), "")))

    p <- plotly::plot_ly()
    for (k in 1:4) {
      dk <- d |> filter(pos_top == k)
      p <- p |> plotly::add_bars(
        data = dk, x = ~n, y = ~selecao, orientation = "h",
        name = a6_nomes_podio[k],
        marker = list(color = a6_cores_podio[k], opacity = dk$opac,
                      line = list(color = "white", width = 1)),
        hovertext = ~hover, hoverinfo = "text"
      )
    }
    p |>
      plotly::layout(
        barmode = "stack",
        font = list(family = "Lato"),
        xaxis = list(title = "Número de vezes", dtick = 1, gridcolor = "#ECF0F1"),
        yaxis = list(title = "", categoryorder = "array",
                     categoryarray = rev(ordem)),
        legend = list(orientation = "h", x = 0, y = 1.08,
                      traceorder = "normal"),
        margin = list(l = 10, r = 10, t = 10, b = 40)
      ) |>
      plotly::config(displaylogo = FALSE,
             modeBarButtonsToRemove = c("lasso2d", "select2d"))
  })

  output$a6_rodape_podio <- renderText({
    cp <- a6_copas_validas()
    n_podio <- a6_top4 |> filter(year %in% cp$year) |> distinct(team) |> nrow()
    paste0(n_podio, " seleções terminaram entre as 4 primeiras e ",
           n_distinct(cp$winner), " foram campeãs entre ", min(cp$year),
           " e ", max(cp$year), ".")
  })

  # ---- Gráfico 2: anfitriões (halteres) -------------------------------------
  a6_dados_casa <- reactive({
    anos <- a6_copas_validas()$year
    filter(a6_anfitrioes, year %in% anos)
  })

  output$a6_graf_casa <- plotly::renderPlotly({
    d <- a6_dados_casa()
    ano <- a6_ed()

    d <- d |>
      mutate(
        cor  = ifelse(pos_casa <= 4, a6_cores_podio[pmin(pos_casa, 4)], "#18BC9C"),
        opac = if (is.na(ano)) 1 else ifelse(year == ano, 1, 0.25),
        hover = paste0(
          "<b>", rotulo, "</b><br>",
          "Em casa: ", a6_texto_pos(pos_casa), "<br>",
          ifelse(is.na(melhor_fora), "Sem outras participações",
                 paste0("Melhor fora de casa: ", a6_texto_pos(melhor_fora),
                        "<br>Top 4 fora de casa: ", top4_fora, " em ",
                        n_fora, " Copas"))
        )
      )
    d_fora <- d |> filter(!is.na(melhor_fora))

    plotly::plot_ly() |>
      plotly::add_segments(data = d_fora, x = ~pos_casa, xend = ~melhor_fora,
                   y = ~rotulo, yend = ~rotulo,
                   line = list(color = "#BDC3C7", width = 3),
                   hoverinfo = "none", showlegend = FALSE) |>
      # círculo branco maior: aparece como anel quando os dois pontos coincidem
      plotly::add_markers(data = d_fora, x = ~melhor_fora, y = ~rotulo,
                  name = "Melhor colocação fora de casa",
                  marker = list(size = 20, color = "white", opacity = d_fora$opac,
                                line = list(color = "#7B8A8B", width = 2)),
                  hovertext = ~hover, hoverinfo = "text") |>
      plotly::add_markers(data = d, x = ~pos_casa, y = ~rotulo,
                  name = "Em casa",
                  marker = list(size = 12, color = d$cor, opacity = d$opac,
                                line = list(color = "#2C3E50", width = 1)),
                  hovertext = ~hover, hoverinfo = "text") |>
      plotly::layout(
        font = list(family = "Lato"),
        xaxis = list(title = "Colocação final (mais à direita = melhor)",
                     range = c(5.5, 0.5), zeroline = FALSE,
                     tickvals = 1:5,
                     ticktext = c("1º", "2º", "3º", "4º", "Fora do top 4"),
                     gridcolor = "#ECF0F1"),
        yaxis = list(title = "", categoryorder = "array",
                     categoryarray = rev(d$rotulo)),
        legend = list(orientation = "h", x = 0, y = 1.08),
        margin = list(l = 10, r = 10, t = 10, b = 40)
      ) |>
      plotly::config(displaylogo = FALSE,
             modeBarButtonsToRemove = c("lasso2d", "select2d"))
  })

  output$a6_rodape_casa <- renderText({
    d <- a6_dados_casa()
    igualou <- sum(d$pos_casa <= 4 & d$pos_casa <= d$melhor_fora, na.rm = TRUE)
    paste0(sum(d$pos_casa == 1), " de ", nrow(d), " anfitriões foram campeões e ",
           sum(d$pos_casa <= 4), " terminaram entre os 4 primeiros. ",
           igualou, " chegaram ao top 4 em casa com campanha igual ou melhor ",
           "que a melhor que tiveram fora de casa.")
  })

  # ---- Tabela: ranking histórico -------------------------------------------
  output$a6_tabela <- DT::renderDT({
    anos <- a6_copas_validas()$year
    tab <- a6_colocacoes |>
      filter(year %in% anos) |>
      group_by(team) |>
      summarise(Copas = n(), melhor = min(colocacao), pior = max(colocacao),
                .groups = "drop") |>
      mutate(`Seleção` = traduzir_selecao(team)) |>
      arrange(melhor, desc(Copas), `Seleção`) |>
      select(`Seleção`, `Copas (nº de participações)` = Copas,
             `Melhor colocação` = melhor, `Pior colocação` = pior)

    # Mostra "1º" ... "4º" ou "Fora do top 4", mas ordena pelo número
    render_pos <- DT::JS(
      "function(data, type, row) {",
      "  if (type === 'display') { return data <= 4 ? data + 'º' : 'Fora do top 4'; }",
      "  return data;",
      "}"
    )

    DT::datatable(
      tab, rownames = FALSE, filter = "top", selection = "none",
      class = "hover stripe",
      options = list(
        pageLength = 10, lengthMenu = c(10, 25, 50, 100),
        language = a6_dt_pt,
        columnDefs = list(
          list(targets = c(2, 3), render = render_pos),
          list(targets = 1:3, className = "dt-right")
        )
      )
    ) |>
      DT::formatStyle("Melhor colocação",
                  backgroundColor = DT::styleEqual(1:4, a6_cores_claras),
                  fontWeight = DT::styleInterval(4, c("bold", "normal")))
  })
}
