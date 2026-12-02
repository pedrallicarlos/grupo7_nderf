# ==============================================================================
# ABA 10: CONDIÇÃO CLÍNICA, IDIOMA E CONSULTA À BASE
# ==============================================================================

aba10_ui <- function(id) {
  ns <- NS(id)

  nav_panel(
    title = "10. Clínico & Base",
    layout_sidebar(
      sidebar = sidebar(
        width = 264, open = "always",
        div(class = "sidebar-section-title", style = "margin-top:0;", "Filtros do Perfil Clínico"),
        checkboxGroupInput(
          ns("clinica"), "Registro de Morte Clínica",
          choices = c("Com Morte Clínica", "Sem Morte Clínica"),
          selected = c("Com Morte Clínica", "Sem Morte Clínica")
        ),
        sliderInput(
          ns("greyson"), "Faixa da Escala Greyson",
          min = 0, max = 27, value = c(0, 27), step = 1, ticks = FALSE
        ),
        sliderInput(
          ns("nai"), "Nº de Fenômenos Identificados",
          min = 0, max = 6, value = c(0, 6), step = 1, ticks = FALSE
        ),
        selectizeInput(
          ns("idioma"), "Idioma do Relato",
          choices = IDIOMAS_DISPONIVEIS,
          selected = NULL,
          multiple = TRUE,
          options = list(placeholder = "Todos os idiomas")
        ),
        tags$hr(style = "margin:4px 0; border-color:#94A3B8;"),
        downloadButton(
          ns("download"), "Exportar Recorte (.csv)",
          class = "btn-sm btn-primary w-100"
        ),
        uiOutput(ns("resumo"))
      ),

      div(
        class = "tab-banner",
        div(
          p(class = "tab-banner-title", "Condição Clínica, Complexidade Fenomenológica e Consulta à Base"),
          p(class = "tab-banner-sub", "Papel da morte clínica frente ao acúmulo de fenômenos na Escala Greyson, perfil por idioma e consulta direta aos registros.")
        )
      ),

      layout_columns(
        col_widths = c(7, 5), class = "mb-2", gap = "10px",
        card(
          full_screen = TRUE,
          card_header("Escala Greyson por Acúmulo de Fenômenos e Condição Clínica"),
          card_body(plotlyOutput(ns("plot_clinica"), height = ALTURA_G1))
        ),
        card(
          full_screen = TRUE,
          card_header("Pontuação Média na Escala Greyson por Idioma"),
          card_body(plotlyOutput(ns("plot_idioma"), height = ALTURA_G1))
        )
      ),

      card(
        card_header("Consulta Interativa aos Registros Filtrados"),
        card_body(DTOutput(ns("tabela")))
      )
    )
  )
}

aba10_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    d10 <- reactive({
      validate(need(length(input$clinica) > 0, "Selecione ao menos um status de morte clínica."))
      df <- dados_nde |>
        filter(
          as.character(clinical_lbl) %in% input$clinica,
          is.na(greyson_score) | (greyson_score >= input$greyson[1] & greyson_score <= input$greyson[2]),
          n_ai >= input$nai[1],
          n_ai <= input$nai[2]
        )
      if (length(input$idioma) > 0) {
        df <- df |> filter(language_pt %in% input$idioma)
      }
      df
    })

    output$resumo <- renderUI({
      df <- d10()
      c_sim <- df |> filter(ai_clinical)
      c_nao <- df |> filter(!ai_clinical)

      div(
        class = "sidebar-summary",
        tags$div(style = "font-weight:800; color:#0F2942; margin-bottom:3px;", "PERFIL DA CONSULTA"),
        tags$div("Registros filtrados: ", tags$strong(fmt_int(nrow(df)))),
        tags$div("Greyson médio (Clínica): ", tags$strong(ifelse(nrow(c_sim) > 0, fmt_dec(mean(c_sim$greyson_score, na.rm = TRUE), 0.01), "—"))),
        tags$div("Greyson médio (Sem Clín.): ", tags$strong(ifelse(nrow(c_nao) > 0, fmt_dec(mean(c_nao$greyson_score, na.rm = TRUE), 0.01), "—"))),
        div(class = "sidebar-note", "O botão acima exporta exatamente o subconjunto exibido na tabela de consulta.")
      )
    })

    output$plot_clinica <- renderPlotly({
      df <- d10() |> filter(!is.na(greyson_score))
      validate(need(nrow(df) > 0, "Sem relatos no recorte."))

      niveis_grp <- c("0 fenômeno(s)", "1 fenômeno(s)", "2 fenômeno(s)", "3+ fenômenos")
      res <- df |>
        mutate(outros_grp = factor(
          ifelse(n_ai_sem_clinica >= 3, "3+ fenômenos", paste0(n_ai_sem_clinica, " fenômeno(s)")),
          levels = niveis_grp
        )) |>
        group_by(outros_grp, clinical_lbl) |>
        summarise(
          n = n(),
          mean_g = mean(greyson_score, na.rm = TRUE),
          pct_v  = 100 * mean(is_valid_nde, na.rm = TRUE),
          .groups = "drop"
        )

      p <- plot_ly(
        data = res,
        x = ~outros_grp, y = ~mean_g,
        color = ~clinical_lbl, colors = CORES_CLINICA,
        type = "bar",
        marker = list(line = list(color = "#FFFFFF", width = 1)),
        text = ~sprintf("<b>%.2f</b><br>(n=%d)", mean_g, n),
        textposition = "outside", cliponaxis = FALSE,
        textfont = list(size = 10.5, color = COR_TEXTO),
        customdata = ~paste0(
          "<b>", clinical_lbl, " — ", outros_grp, "</b><br>",
          "Greyson médio: <b>", sprintf("%.2f", mean_g), "</b><br>",
          "% EQM Validada (≥ 7): <b>", sprintf("%.1f%%", pct_v), "</b><br>",
          "Relatos: ", n
        ),
        hovertemplate = "%{customdata}<extra></extra>"
      ) |>
        layout(
          barmode = "group",
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.13, yanchor = "top", title = list(text = "")),
          xaxis = list(
            title = list(text = "<b>Outros fenômenos identificados (além de Morte Clínica)</b>", font = list(size = 11.5, color = COR_TEXTO)),
            categoryorder = "array", categoryarray = as.list(niveis_grp),
            showline = TRUE, linecolor = COR_EIXO
          ),
          yaxis = list(
            title = list(text = "<b>Pontuação Greyson Média</b>", font = list(size = 11.5, color = COR_TEXTO)),
            range = c(0, max(res$mean_g, 4) * 1.32),
            gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
          ),
          margin = list(l = 54, r = 14, t = 34, b = 46),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })

    output$plot_idioma <- renderPlotly({
      df <- d10()
      validate(need(nrow(df) > 0, "Sem relatos no recorte."))

      res <- df |>
        group_by(language_pt) |>
        summarise(
          n = n(),
          mean_g = mean(greyson_score, na.rm = TRUE),
          pct_v  = 100 * mean(is_valid_nde, na.rm = TRUE),
          .groups = "drop"
        ) |>
        mutate(
          mean_g = replace_na(mean_g, 0),
          lbl_y = paste0(language_pt, " (n=", n, ")")
        ) |>
        arrange(mean_g, n)

      med_g_rec <- mean(df$greyson_score, na.rm = TRUE)

      p <- plot_ly(
        data = res,
        x = ~mean_g, y = ~lbl_y,
        type = "bar", orientation = "h",
        marker = list(
          color = ifelse(res$mean_g >= 7, COR_VERMELHO, COR_BARRA),
          line = list(color = COR_PRIMARIA, width = 0.7)
        ),
        text = ~sprintf(" <b>%.1f</b>", mean_g),
        textposition = "outside", cliponaxis = FALSE,
        textfont = list(size = 10.8, color = COR_TEXTO),
        customdata = ~paste0(
          "<b>", language_pt, "</b><br>",
          "Relatos: <b>", n, "</b><br>",
          "Greyson médio: <b>", sprintf("%.2f", mean_g), "</b> | % ≥ 7: ", sprintf("%.1f%%", pct_v)
        ),
        hovertemplate = "%{customdata}<extra></extra>"
      ) |>
        layout(
          showlegend = FALSE,
          shapes = list(
            list(
              type = "line", x0 = med_g_rec, x1 = med_g_rec, y0 = 0, y1 = 1, yref = "paper",
              line = list(color = COR_PRIMARIA, width = 1.8, dash = "dash")
            )
          ),
          xaxis = list(
            title = list(text = "<b>Greyson médio (linha tracejada = média do recorte)</b>", font = list(size = 11, color = COR_TEXTO)),
            range = c(0, max(res$mean_g, 4, na.rm = TRUE) * 1.26),
            gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
          ),
          yaxis = list(
            title = "", categoryorder = "array", categoryarray = as.list(res$lbl_y),
            automargin = TRUE, showgrid = FALSE, showline = TRUE, linecolor = COR_EIXO,
            tickfont = list(size = 11, color = COR_TEXTO)
          ),
          margin = list(l = 10, r = 68, t = 10, b = 44),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })

    output$tabela <- renderDT({
      tab <- d10() |>
        transmute(
          `Relato` = entry_id,
          `Gênero` = as.character(gender_lbl),
          `Categoria` = as.character(category_grp),
          `Classificação` = classification_pt,
          `País` = country_pt,
          `Idioma` = language_pt,
          `Ano` = exp_year,
          `Greyson` = greyson_score,
          `Caracteres` = narrative_length,
          `Espera (anos)` = round(interval_anos, 1),
          `Nº Fenôm.` = n_ai,
          `Fenômenos Identificados` = ai_resumo
        )
      dt_padrao(tab, page_len = 10, dom = "lftip")
    })

    output$download <- downloadHandler(
      filename = function() {
        paste0("eqm_recorte_", format(Sys.Date(), "%Y-%m-%d"), ".csv")
      },
      content = function(file) {
        write_csv(d10() |> select(
          entry_id, gender_lbl, category_pt, classification_pt, country_pt,
          language_pt, exp_year, post_year, interval_anos, greyson_score,
          narrative_length, n_ai, all_of(AI_COLS)
        ), file)
      }
    )
  })
}
