# ==============================================================================
# ABA 2: VALIDAÇÃO E CONSISTÊNCIA DAS CLASSIFICAÇÕES
# ==============================================================================

aba02_ui <- function(id) {
  ns <- NS(id)

  nav_panel(
    title = "2. Validação",
    layout_sidebar(
      sidebar = sidebar(
        width = 264, open = "always",
        div(class = "sidebar-section-title", style = "margin-top:0;", "Critério da Escala Greyson"),
        sliderInput(
          ns("corte"), "Limiar de Validação (Padrão = 7)",
          min = 1, max = 20, value = 7, step = 1, ticks = FALSE
        ),
        tags$hr(style = "margin:4px 0; border-color:#94A3B8;"),
        div(class = "sidebar-section-title", "Recorte de Classificações"),
        selectizeInput(
          ns("classes"), "Classificações Incluídas",
          choices = CLASSES_DISPONIVEIS,
          selected = CLASSES_DISPONIVEIS,
          multiple = TRUE,
          options = list(placeholder = "Selecione classificações...")
        ),
        checkboxInput(
          ns("agrupar_raras"),
          "Agrupar categorias raras na matriz",
          value = TRUE
        ),
        uiOutput(ns("resumo"))
      ),

      div(
        class = "tab-banner",
        div(
          p(class = "tab-banner-title", "Consistência das Classificações e Validação Psicométrica"),
          p(class = "tab-banner-sub", "Confronto entre os rótulos editoriais do acervo e o critério quantitativo da Escala Greyson (0 a 32 pontos).")
        )
      ),

      layout_columns(
        col_widths = c(6, 6), class = "mb-2", gap = "10px",
        card(
          full_screen = TRUE,
          card_header("Concordância entre Categoria Editorial e Classificação"),
          card_body(plotlyOutput(ns("plot_matriz"), height = ALTURA_G2))
        ),
        card(
          full_screen = TRUE,
          card_header("Pontuação na Escala Greyson por Classificação"),
          card_body(plotlyOutput(ns("plot_greyson"), height = ALTURA_G2))
        )
      ),

      card(
        card_header("Auditoria dos Cruzamentos entre Categoria, Classificação e Escala Greyson"),
        card_body(DTOutput(ns("tabela")))
      )
    )
  )
}

aba02_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    d2 <- reactive({
      validate(need(length(input$classes) > 0, "Selecione ao menos uma classificação."))
      dados_nde |>
        filter(classification_pt %in% input$classes) |>
        mutate(
          cat_plot = if (isTRUE(input$agrupar_raras)) as.character(category_grp) else category_pt,
          atinge_corte = !is.na(greyson_score) & greyson_score >= input$corte
        )
    })

    output$resumo <- renderUI({
      df <- d2()
      df_nde <- df |> filter(classification_pt == "EQM Confirmada")
      pct_nde_val <- ifelse(nrow(df_nde) > 0, 100 * mean(df_nde$atinge_corte, na.rm = TRUE), NA_real_)
      n_div <- sum(df$category_pt != df$classification_pt, na.rm = TRUE)

      div(
        class = "sidebar-summary",
        tags$div(style = "font-weight:800; color:#0F2942; margin-bottom:3px;", "DIAGNÓSTICO DE CONSISTÊNCIA"),
        tags$div("Relatos avaliados: ", tags$strong(fmt_int(nrow(df)))),
        tags$div(
          sprintf("EQM com Greyson ≥ %d: ", input$corte),
          tags$strong(fmt_pct(pct_nde_val))
        ),
        tags$div("Divergências entre rótulos: ", tags$strong(fmt_int(n_div))),
        div(
          class = "sidebar-note",
          "Na literatura, pontuação Greyson ≥ 7 caracteriza EQM validada — boa parte dos relatos classificados editorialmente como EQM fica abaixo desse patamar."
        )
      )
    })

    output$plot_matriz <- renderPlotly({
      df <- d2()
      validate(need(nrow(df) > 0, "Sem relatos no recorte."))

      mat_df <- df |>
        count(cat_plot, classification_pt, name = "n") |>
        complete(cat_plot, classification_pt, fill = list(n = 0)) |>
        mutate(z_val = log1p(n))

      ord_x <- df |> count(classification_pt, sort = TRUE) |> pull(classification_pt)
      ord_y <- df |> count(cat_plot, sort = TRUE) |> pull(cat_plot)

      lim_cor <- max(mat_df$z_val, na.rm = TRUE) * 0.48
      anots <- lapply(which(mat_df$n > 0), function(i) {
        list(
          x = mat_df$classification_pt[i],
          y = mat_df$cat_plot[i],
          text = paste0("<b>", mat_df$n[i], "</b>"),
          showarrow = FALSE,
          font = list(
            size = 11.5,
            color = ifelse(mat_df$z_val[i] >= lim_cor, "#FFFFFF", COR_TEXTO)
          )
        )
      })

      p <- plot_ly(
        data = mat_df,
        x = ~classification_pt,
        y = ~cat_plot,
        z = ~z_val,
        type = "heatmap",
        colorscale = list(c(0, "#F8FAFC"), c(0.25, "#BAE6FD"), c(0.60, "#0284C7"), c(1, "#0F2942")),
        showscale = FALSE,
        customdata = ~n,
        hovertemplate = "<b>Categoria:</b> %{y}<br><b>Classificação:</b> %{x}<br><b>Relatos:</b> %{customdata}<extra></extra>"
      ) |>
        layout(
          annotations = anots,
          xaxis = list(
            title = list(text = "<b>Classificação</b>", font = list(size = 12, color = COR_TEXTO)),
            categoryorder = "array", categoryarray = as.list(ord_x),
            tickangle = -25, automargin = TRUE, tickfont = list(size = 11, color = COR_TEXTO)
          ),
          yaxis = list(
            title = list(text = "<b>Categoria Editorial</b>", font = list(size = 12, color = COR_TEXTO)),
            categoryorder = "array", categoryarray = as.list(rev(ord_y)),
            automargin = TRUE, tickfont = list(size = 10.5, color = COR_TEXTO)
          ),
          margin = list(l = 10, r = 14, t = 10, b = 60),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })

    output$plot_greyson <- renderPlotly({
      df <- d2() |> filter(!is.na(greyson_score))
      validate(need(nrow(df) > 0, "Sem valores válidos na Escala Greyson."))

      cont <- df |>
        count(classification_pt, name = "n_cls") |>
        arrange(desc(n_cls)) |>
        mutate(lbl = paste0(classification_pt, " (n=", n_cls, ")"))

      df_p <- df |>
        left_join(cont, by = "classification_pt") |>
        mutate(lbl = factor(lbl, levels = cont$lbl))

      p <- plot_ly(
        data = df_p,
        x = ~lbl, y = ~greyson_score,
        type = "box",
        boxpoints = "outliers",
        boxmean = TRUE,
        marker = list(color = COR_BARRA_DESTAQUE, size = 5.5, opacity = 0.75),
        line = list(color = COR_PRIMARIA, width = 2),
        fillcolor = "rgba(2, 132, 199, 0.32)",
        hovertemplate = "<b>%{x}</b><br>Escala Greyson: %{y}<extra></extra>"
      ) |>
        layout(
          showlegend = FALSE,
          shapes = list(
            list(
              type = "line", x0 = 0, x1 = 1, xref = "paper",
              y0 = input$corte, y1 = input$corte,
              line = list(color = COR_VERMELHO, width = 2.2, dash = "dash")
            )
          ),
          annotations = list(
            list(
              x = 0.99, y = input$corte, xref = "paper", yref = "y",
              xanchor = "right", yanchor = "bottom", yshift = 4,
              text = sprintf("<b>Limiar Greyson = %d</b>", input$corte),
              showarrow = FALSE,
              font = list(size = 11.5, color = COR_VERMELHO),
              bgcolor = "rgba(255,255,255,0.94)", bordercolor = COR_VERMELHO, borderwidth = 1, borderpad = 3
            )
          ),
          xaxis = list(
            title = "",
            categoryorder = "array", categoryarray = as.list(cont$lbl),
            tickangle = -22, automargin = TRUE, showline = TRUE, linecolor = COR_EIXO,
            tickfont = list(size = 10.5, color = COR_TEXTO)
          ),
          yaxis = list(
            title = list(text = "<b>Pontuação na Escala Greyson (0–32)</b>", font = list(size = 12, color = COR_TEXTO)),
            range = c(-0.5, 29),
            gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
          ),
          margin = list(l = 56, r = 14, t = 12, b = 60),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })

    output$tabela <- renderDT({
      df <- d2()
      tab <- df |>
        group_by(`Categoria Editorial` = cat_plot, `Classificação` = classification_pt) |>
        summarise(
          `Relatos (n)` = n(),
          `Greyson Mediano` = round(median(greyson_score, na.rm = TRUE), 1),
          `Greyson Médio` = round(mean(greyson_score, na.rm = TRUE), 2),
          `Intervalo Q1–Q3` = sprintf("%.1f – %.1f", quantile(greyson_score, 0.25, na.rm = TRUE), quantile(greyson_score, 0.75, na.rm = TRUE)),
          `% ≥ Limiar` = round(100 * mean(atinge_corte, na.rm = TRUE), 1),
          .groups = "drop"
        ) |>
        mutate(`Coincide Rótulo?` = ifelse(`Categoria Editorial` == `Classificação`, "Sim", "Diverge")) |>
        arrange(desc(`Relatos (n)`))
      dt_padrao(tab, page_len = 8)
    })
  })
}
