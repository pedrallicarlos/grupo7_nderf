# ==============================================================================
# ABA 9: LINHA DO TEMPO — EVOLUÇÃO HISTÓRICA (1936–2024)
# ==============================================================================

aba09_ui <- function(id) {
  ns <- NS(id)

  nav_panel(
    title = "9. Linha do Tempo",
    layout_sidebar(
      sidebar = sidebar(
        width = 264, open = "always",
        div(class = "sidebar-section-title", style = "margin-top:0;", "Recorte Histórico"),
        sliderInput(
          ns("anos"), "Período da Experiência",
          min = 1936, max = 2024, value = c(1950, 2024), step = 1, sep = "", ticks = FALSE
        ),
        selectInput(
          ns("ai_foco"), "Fenômeno para Tendência Histórica",
          choices = setNames(AI_COLS, unname(AI_LABELS)),
          selected = "ai_obe"
        ),
        checkboxGroupInput(
          ns("genero"), "Gênero",
          choices = c("Feminino", "Masculino"),
          selected = c("Feminino", "Masculino"),
          inline = TRUE
        ),
        radioButtons(
          ns("metrica_evol"), "Indicador no Gráfico de Evolução",
          choices = c(
            "Tempo de Espera até Registro (Anos)" = "lat",
            "Extensão Mediana do Relato" = "len",
            "Pontuação Greyson Média" = "grey"
          ),
          selected = "lat"
        ),
        uiOutput(ns("resumo"))
      ),

      div(
        class = "tab-banner",
        div(
          p(class = "tab-banner-title", "Evolução Histórica dos Relatos e Tempo de Espera (1936–2024)"),
          p(class = "tab-banner-sub", "Trajetória por década do volume de experiências datadas, da incidência de fenômenos e da latência até a publicação.")
        )
      ),

      layout_columns(
        col_widths = c(6, 6), class = "mb-2", gap = "10px",
        card(
          full_screen = TRUE,
          card_header("Volume de Experiências e Prevalência do Fenômeno por Década"),
          card_body(plotlyOutput(ns("plot_decadas"), height = ALTURA_G2))
        ),
        card(
          full_screen = TRUE,
          card_header("Evolução Histórica do Indicador Selecionado"),
          card_body(plotlyOutput(ns("plot_metrica"), height = ALTURA_G2))
        )
      ),

      card(
        card_header("Série Histórica Consolidada por Década"),
        card_body(DTOutput(ns("tabela")))
      )
    )
  )
}

aba09_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    d9 <- reactive({
      validate(need(length(input$genero) > 0, "Selecione ao menos um gênero."))
      dados_nde |>
        filter(
          !is.na(exp_year),
          exp_year >= input$anos[1],
          exp_year <= input$anos[2],
          as.character(gender_lbl) %in% input$genero
        )
    })

    d9_decadas <- reactive({
      df <- d9()
      validate(need(nrow(df) > 0, "Nenhum relato com data da experiência no período selecionado."))
      ai_col <- input$ai_foco

      df |>
        mutate(dec_num = floor(exp_year / 10) * 10) |>
        group_by(dec_num, exp_decade) |>
        summarise(
          n = n(),
          pct_nde = 100 * mean(category_grp == "EQM Confirmada"),
          pct_ai  = 100 * mean(.data[[ai_col]], na.rm = TRUE),
          mean_grey = mean(greyson_score, na.rm = TRUE),
          med_grey  = median(greyson_score, na.rm = TRUE),
          pct_val   = 100 * mean(is_valid_nde, na.rm = TRUE),
          med_len   = median(narrative_length, na.rm = TRUE),
          n_int     = sum(!is.na(interval_anos)),
          med_lat   = ifelse(n_int > 0, median(interval_anos, na.rm = TRUE), NA_real_),
          .groups = "drop"
        ) |>
        arrange(dec_num)
    })

    output$resumo <- renderUI({
      df <- d9()
      dec <- d9_decadas()
      pico <- dec |> arrange(desc(n)) |> slice_head(n = 1)
      div(
        class = "sidebar-summary",
        tags$div(style = "font-weight:800; color:#0F2942; margin-bottom:3px;", "SÍNTESE TEMPORAL"),
        tags$div("Relatos datados: ", tags$strong(fmt_int(nrow(df)))),
        tags$div("Década de pico: ", tags$strong(sprintf("%s (%d relatos)", pico$exp_decade, pico$n))),
        tags$div("Ano mediano: ", tags$strong(fmt_int(median(df$exp_year, na.rm = TRUE)))),
        div(class = "sidebar-note", "Registros sem data informada para a experiência são omitidos nesta linha do tempo.")
      )
    })

    output$plot_decadas <- renderPlotly({
      dec <- d9_decadas()
      nome_ai <- AI_LABELS[[input$ai_foco]]

      p <- plot_ly(dec) |>
        add_bars(
          x = ~exp_decade, y = ~n,
          name = "Volume de relatos (n)",
          marker = list(color = COR_BARRA, line = list(color = COR_PRIMARIA, width = 0.8)),
          text = ~paste0("<b>", n, "</b>"),
          textposition = "outside", cliponaxis = FALSE,
          textfont = list(size = 11, color = COR_PRIMARIA),
          hovertemplate = "<b>%{x}</b><br>Relatos: <b>%{y}</b><extra></extra>"
        ) |>
        add_trace(
          x = ~exp_decade, y = ~pct_ai,
          name = paste0("% ", nome_ai),
          yaxis = "y2",
          type = "scatter", mode = "lines+markers",
          line = list(color = COR_VERMELHO, width = 3.2),
          marker = list(color = COR_VERMELHO, size = 9.5, line = list(color = "#FFFFFF", width = 1.6)),
          hovertemplate = paste0("<b>%{x}</b><br>", nome_ai, ": <b>%{y:.1f}%</b><extra></extra>")
        ) |>
        layout(
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.13, yanchor = "top", title = list(text = "")),
          xaxis = list(title = "", categoryorder = "array", categoryarray = as.list(dec$exp_decade), showline = TRUE, linecolor = COR_EIXO, tickfont = list(size = 10.5, color = COR_TEXTO)),
          yaxis = list(
            title = list(text = "<b>Nº de experiências</b>", font = list(size = 11.5, color = COR_PRIMARIA)),
            range = c(0, max(dec$n, 5) * 1.25),
            gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
          ),
          yaxis2 = list(
            title = list(text = paste0("<b>% ", nome_ai, "</b>"), font = list(size = 11.5, color = COR_VERMELHO)),
            overlaying = "y", side = "right",
            range = c(0, 108), ticksuffix = "%", showgrid = FALSE
          ),
          margin = list(l = 54, r = 62, t = 34, b = 38),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })

    output$plot_metrica <- renderPlotly({
      dec <- d9_decadas()
      met <- input$metrica_evol

      if (met == "lat") {
        dec_p <- dec |> filter(!is.na(med_lat))
        validate(need(nrow(dec_p) > 0, "Sem dados de tempo de espera neste recorte."))
        y_val <- dec_p$med_lat
        y_tit <- "<b>Tempo mediano até o registro (anos)</b>"
        cor_l <- COR_VERDE
        lbl_t <- sprintf("<b>%.1fa</b>", y_val)
        tt    <- paste0("<b>", dec_p$exp_decade, "</b><br>Espera mediana: <b>", sprintf("%.1f anos", y_val), "</b> (n=", dec_p$n_int, " com ambas as datas)")
      } else if (met == "len") {
        dec_p <- dec
        y_val <- dec_p$med_len
        y_tit <- "<b>Extensão mediana do relato (caracteres)</b>"
        cor_l <- COR_BARRA_DESTAQUE
        lbl_t <- paste0("<b>", fmt_int(y_val), "</b>")
        tt    <- paste0("<b>", dec_p$exp_decade, "</b><br>Mediana: <b>", fmt_int(y_val), " car.</b> (n=", dec_p$n, ")")
      } else {
        dec_p <- dec
        y_val <- dec_p$mean_grey
        y_tit <- "<b>Pontuação Greyson Média</b>"
        cor_l <- COR_AMBAR
        lbl_t <- sprintf("<b>%.2f</b>", y_val)
        tt    <- paste0("<b>", dec_p$exp_decade, "</b><br>Greyson médio: <b>", sprintf("%.2f", y_val), "</b> | % ≥ 7: ", sprintf("%.1f%%", dec_p$pct_val))
      }

      p <- plot_ly(
        x = dec_p$exp_decade, y = y_val,
        type = "scatter", mode = "lines+markers+text",
        line = list(color = cor_l, width = 3.2),
        marker = list(color = cor_l, size = 10.5, line = list(color = "#FFFFFF", width = 1.6)),
        text = lbl_t,
        textposition = "top center",
        textfont = list(size = 11, color = cor_l),
        hovertext = tt, hoverinfo = "text"
      ) |>
        layout(
          showlegend = FALSE,
          xaxis = list(title = "", categoryorder = "array", categoryarray = as.list(dec_p$exp_decade), showline = TRUE, linecolor = COR_EIXO, tickfont = list(size = 10.5, color = COR_TEXTO)),
          yaxis = list(
            title = list(text = y_tit, font = list(size = 11.5, color = COR_TEXTO)),
            range = c(0, max(y_val, 1, na.rm = TRUE) * 1.25),
            gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
          ),
          margin = list(l = 60, r = 18, t = 18, b = 38),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })

    output$tabela <- renderDT({
      nome_ai <- AI_LABELS[[input$ai_foco]]
      tab <- d9_decadas() |>
        transmute(
          `Década` = exp_decade,
          `Relatos (n)` = n,
          `% EQM Conf.` = round(pct_nde, 1),
          `Greyson Médio` = round(mean_grey, 2),
          `% Greyson ≥ 7` = round(pct_val, 1),
          `Mediana Car.` = round(med_len, 0),
          `Espera Med. (anos)` = ifelse(is.na(med_lat), NA_real_, round(med_lat, 1)),
          pct_ai_foco = round(pct_ai, 1)
        )
      names(tab)[ncol(tab)] <- paste0("% ", nome_ai)
      dt_padrao(tab, page_len = 10, dom = "t")
    })
  })
}
