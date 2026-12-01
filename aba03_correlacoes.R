# ==============================================================================
# ABA 3: ASSOCIAÇÕES E CORRELAÇÕES (ORDENAÇÃO CORRIGIDA E LEITURA DIRETA)
# ==============================================================================

aba03_ui <- function(id) {
  ns <- NS(id)

  nav_panel(
    title = "3. Correlações",
    layout_sidebar(
      sidebar = sidebar(
        width = 264, open = "always",
        div(class = "sidebar-section-title", style = "margin-top:0;", "Estilo de Visualização"),
        radioButtons(
          ns("modo"), "Formato dos Gráficos",
          choices = c(
            "Taxa de Validação + Média (Limpo)" = "combo",
            "Boxplot Ordenado + Média" = "boxplot",
            "Mapa de Densidade 2D + Tendência" = "densidade"
          ),
          selected = "combo"
        ),
        tags$hr(style = "margin:4px 0; border-color:#94A3B8;"),
        div(class = "sidebar-section-title", "Parâmetros Estatísticos"),
        radioButtons(
          ns("metodo"), "Coeficiente de Correlação",
          choices = c("Spearman (ρ — robusto)" = "spearman", "Pearson (r — linear)" = "pearson"),
          selected = "spearman"
        ),
        radioButtons(
          ns("status"), "Filtro pela Escala Greyson",
          choices = c(
            "Todos os relatos" = "todos",
            "Apenas Validada (≥ 7)" = "val",
            "Abaixo do corte (< 7)" = "abaixo"
          ),
          selected = "todos"
        ),
        checkboxInput(ns("sem_extremos"), "Remover relatos > 40.000 caracteres", value = FALSE),
        uiOutput(ns("resumo"))
      ),

      div(
        class = "tab-banner",
        div(
          p(class = "tab-banner-title", "Fatores Associados à Intensidade das Experiências"),
          p(class = "tab-banner-sub", "Análise da relação entre tempo de espera até o registro, detalhamento narrativo e profundidade na Escala Greyson.")
        )
      ),

      layout_columns(
        col_widths = c(6, 6), class = "mb-2", gap = "10px",
        card(
          full_screen = TRUE,
          card_header("Tempo até o Registro × Pontuação na Escala Greyson"),
          card_body(plotlyOutput(ns("plot_intervalo"), height = ALTURA_G2))
        ),
        card(
          full_screen = TRUE,
          card_header("Extensão do Relato × Intensidade na Escala Greyson"),
          card_body(plotlyOutput(ns("plot_length"), height = ALTURA_G2))
        )
      ),

      card(
        card_header("Síntese dos Testes de Correlação Estatística"),
        card_body(DTOutput(ns("tabela")))
      )
    )
  )
}

aba03_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    d3 <- reactive({
      df <- dados_nde |> filter(!is.na(greyson_score))
      if (identical(input$status, "val")) {
        df <- df |> filter(greyson_score >= 7)
      } else if (identical(input$status, "abaixo")) {
        df <- df |> filter(greyson_score < 7)
      }
      if (isTRUE(input$sem_extremos)) {
        df <- df |> filter(narrative_length <= 40000)
      }
      df
    })

    # Helper interno para desenhar gráficos por faixas SEMPRE na ordem correta
    desenhar_faixas_greyson <- function(df_f, res_f, titulo_x, selo, cor_barra, modo_vis, status_filtro) {
      # Garante ordenação explícita (evita ordenação alfabética e linhas cruzadas no Plotly)
      res_f <- res_f |> arrange(faixa)
      ordem_eixo <- as.list(as.character(res_f$lbl))

      df_f <- df_f |>
        left_join(res_f |> select(faixa, lbl), by = "faixa") |>
        mutate(lbl = factor(as.character(lbl), levels = as.character(res_f$lbl))) |>
        arrange(faixa)

      usar_combo <- identical(modo_vis, "combo") && identical(status_filtro, "todos")

      if (usar_combo) {
        p <- plot_ly(res_f) |>
          add_bars(
            x = ~lbl, y = ~pct_val,
            name = "% EQM Validada (≥ 7)",
            marker = list(color = cor_barra, line = list(color = COR_PRIMARIA, width = 0.9)),
            text = ~sprintf("<b>%.1f%%</b>", pct_val),
            textposition = "outside", cliponaxis = FALSE,
            textfont = list(size = 11, color = COR_PRIMARIA),
            customdata = ~paste0(
              "<b>", faixa, "</b> (n=", n, ")<br>",
              "EQM Validada (≥ 7): <b>", sprintf("%.1f%%", pct_val), "</b><br>",
              "Greyson médio: <b>", sprintf("%.2f", media), "</b> | Mediana: <b>", sprintf("%.1f", med), "</b>"
            ),
            hovertemplate = "%{customdata}<extra></extra>"
          ) |>
          add_trace(
            x = ~lbl, y = ~media,
            name = "Pontuação Média (Greyson)",
            yaxis = "y2",
            type = "scatter", mode = "lines+markers+text",
            line = list(color = COR_VERMELHO, width = 3.2),
            marker = list(symbol = "diamond", size = 10.5, color = COR_VERMELHO, line = list(color = "#FFFFFF", width = 1.6)),
            text = ~sprintf("<b>%.1f</b>", media),
            textposition = "top center",
            textfont = list(size = 11.5, color = COR_VERMELHO),
            hovertemplate = "<b>%{x}</b><br>Greyson médio: <b>%{y:.2f}</b><extra></extra>"
          ) |>
          layout(
            legend = list(orientation = "h", x = 0.01, xanchor = "left", y = 1.14, yanchor = "top"),
            annotations = list(
              list(
                x = 0.99, y = 1.13, xref = "paper", yref = "paper",
                xanchor = "right", yanchor = "top",
                text = selo, showarrow = FALSE,
                font = list(size = 11, color = COR_PRIMARIA),
                bgcolor = "rgba(255,255,255,0.96)", bordercolor = "#CBD5E1", borderwidth = 1, borderpad = 4
              )
            ),
            xaxis = list(
              title = list(text = paste0("<b>", titulo_x, "</b>"), font = list(size = 11.5, color = COR_TEXTO)),
              categoryorder = "array", categoryarray = ordem_eixo,
              showline = TRUE, linecolor = COR_EIXO, tickfont = list(size = 10.5, color = COR_TEXTO)
            ),
            yaxis = list(
              title = list(text = "<b>Taxa de Validação ≥ 7 (%)</b>", font = list(size = 11.5, color = COR_PRIMARIA)),
              range = c(0, max(res_f$pct_val, 20) * 1.30), ticksuffix = "%",
              gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
            ),
            yaxis2 = list(
              title = list(text = "<b>Greyson Médio</b>", font = list(size = 11.5, color = COR_VERMELHO)),
              overlaying = "y", side = "right",
              range = c(0, max(res_f$media, 5) * 1.38), showgrid = FALSE
            ),
            margin = list(l = 56, r = 56, t = 44, b = 56),
            paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
          )
      } else {
        # Boxplot estritamente ordenado + linha da média sem cruzamentos + linha de corte Greyson = 7
        anots_media <- lapply(seq_len(nrow(res_f)), function(i) {
          list(
            x = as.character(res_f$lbl[i]),
            y = res_f$media[i],
            yshift = 15,
            text = sprintf("<b>%.1f</b>", res_f$media[i]),
            showarrow = FALSE,
            font = list(size = 11, color = COR_VERMELHO),
            bgcolor = "rgba(255,255,255,0.92)",
            bordercolor = "rgba(220,38,38,0.35)",
            borderwidth = 1,
            borderpad = 2
          )
        })

        anot_selo <- list(
          x = 0.99, y = 1.13, xref = "paper", yref = "paper",
          xanchor = "right", yanchor = "top",
          text = selo, showarrow = FALSE,
          font = list(size = 11, color = COR_PRIMARIA),
          bgcolor = "rgba(255,255,255,0.96)", bordercolor = "#CBD5E1", borderwidth = 1, borderpad = 4
        )

        p <- plot_ly() |>
          add_boxplot(
            data = df_f,
            x = ~lbl, y = ~greyson_score,
            name = "Distribuição (Caixa)",
            boxpoints = "outliers",
            fillcolor = "rgba(2, 132, 199, 0.25)",
            line = list(color = COR_PRIMARIA, width = 1.9),
            marker = list(color = cor_barra, size = 5.5, opacity = 0.75),
            hovertemplate = "<b>%{x}</b><br>Escala Greyson: %{y}<extra></extra>"
          ) |>
          add_trace(
            data = res_f,
            x = ~lbl, y = ~media,
            type = "scatter", mode = "lines+markers",
            name = "Pontuação Média",
            line = list(color = COR_VERMELHO, width = 3),
            marker = list(symbol = "diamond", size = 10, color = COR_VERMELHO, line = list(color = "#FFFFFF", width = 1.6)),
            customdata = ~paste0(
              "<b>", faixa, "</b> (n=", n, ")<br>",
              "Média Greyson: <b>", sprintf("%.2f", media), "</b><br>",
              "Mediana: <b>", sprintf("%.1f", med), "</b><br>",
              "Taxa validada (≥ 7): <b>", sprintf("%.1f%%", pct_val), "</b>"
            ),
            hovertemplate = "%{customdata}<extra></extra>"
          ) |>
          layout(
            legend = list(orientation = "h", x = 0.01, xanchor = "left", y = 1.14, yanchor = "top"),
            shapes = list(
              list(
                type = "line", x0 = 0, x1 = 1, xref = "paper",
                y0 = 7, y1 = 7,
                line = list(color = COR_CINZA, width = 1.6, dash = "dot")
              )
            ),
            annotations = c(anots_media, list(anot_selo)),
            xaxis = list(
              title = list(text = paste0("<b>", titulo_x, "</b>"), font = list(size = 11.5, color = COR_TEXTO)),
              categoryorder = "array", categoryarray = ordem_eixo,
              showline = TRUE, linecolor = COR_EIXO, tickfont = list(size = 10.5, color = COR_TEXTO)
            ),
            yaxis = list(
              title = list(text = "<b>Pontuação na Escala Greyson</b>", font = list(size = 11.5, color = COR_TEXTO)),
              gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
            ),
            margin = list(l = 54, r = 16, t = 44, b = 56),
            paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
          )
      }
      p
    }

    output$resumo <- renderUI({
      df <- d3()
      m <- input$metodo
      simb <- ifelse(m == "spearman", "ρ", "r")
      c_int <- calc_cor(df$interval_anos, df$greyson_score, m)
      c_len <- calc_cor(df$narrative_length, df$greyson_score, m)

      div(
        class = "sidebar-summary",
        tags$div(style = "font-weight:800; color:#0F2942; margin-bottom:3px;", "COEFICIENTES NO RECORTE"),
        tags$div("Espera × Greyson: ", tags$strong(sprintf("%s = %s (p = %s)", simb, fmt_dec(c_int$est, 0.001), fmt_pval(c_int$p)))),
        tags$div("Extensão × Greyson: ", tags$strong(sprintf("%s = %s (p = %s)", simb, fmt_dec(c_len$est, 0.001), fmt_pval(c_len$p)))),
        div(class = "sidebar-note", sprintf("Amostra válida: %d relatos (%d com datas completas de ocorrência e registro).", nrow(df), c_int$n))
      )
    })

    output$plot_intervalo <- renderPlotly({
      df <- d3() |> filter(!is.na(interval_anos))
      validate(need(nrow(df) >= 3, "Poucos relatos com intervalo válido neste recorte."))

      c_res <- calc_cor(df$interval_anos, df$greyson_score, input$metodo)
      simb  <- ifelse(input$metodo == "spearman", "ρ", "r")
      selo  <- sprintf("<b>%s = %s | p = %s (n=%d)</b>", simb, fmt_dec(c_res$est, 0.001), fmt_pval(c_res$p), c_res$n)

      if (!identical(input$modo, "densidade")) {
        df_f <- df |>
          mutate(
            faixa = cut(
              interval_anos,
              breaks = c(-Inf, 1, 5, 15, 30, Inf),
              labels = c("Até 1 ano", "1 a 5 anos", "5 a 15 anos", "15 a 30 anos", "Mais de 30 anos"),
              right = TRUE
            )
          ) |>
          filter(!is.na(faixa)) |>
          mutate(faixa = droplevels(faixa))

        res_f <- df_f |>
          group_by(faixa) |>
          summarise(
            n = n(),
            media = mean(greyson_score, na.rm = TRUE),
            med = median(greyson_score, na.rm = TRUE),
            pct_val = 100 * mean(greyson_score >= 7, na.rm = TRUE),
            .groups = "drop"
          ) |>
          arrange(faixa) |>
          mutate(lbl = paste0(as.character(faixa), "<br>(n=", n, ")"))

        p <- desenhar_faixas_greyson(
          df_f = df_f, res_f = res_f,
          titulo_x = "Faixa de tempo até o registro (ordem cronológica)",
          selo = selo, cor_barra = COR_BARRA,
          modo_vis = input$modo, status_filtro = input$status
        )
      } else {
        xs <- seq(min(df$interval_anos), max(df$interval_anos), length.out = 50)
        ys <- predict(lm(greyson_score ~ interval_anos, data = df), newdata = data.frame(interval_anos = xs))

        p <- plot_ly() |>
          add_histogram2d(
            data = df,
            x = ~interval_anos, y = ~greyson_score,
            nbinsx = 16, nbinsy = 14,
            colorscale = list(c(0, "#F8FAFC"), c(0.15, "#BAE6FD"), c(0.55, "#0284C7"), c(1, "#0F2942")),
            colorbar = list(title = "Relatos", thickness = 12, len = 0.78),
            hovertemplate = "Espera: %{x:.1f} anos<br>Greyson: %{y:.0f}<br><b>Concentração: %{z} relatos</b><extra></extra>"
          ) |>
          add_lines(
            x = xs, y = ys, name = "Tendência linear",
            line = list(color = COR_VERMELHO, width = 3),
            hoverinfo = "none"
          ) |>
          layout(
            showlegend = FALSE,
            annotations = list(
              list(
                x = 0.98, y = 0.97, xref = "paper", yref = "paper",
                xanchor = "right", yanchor = "top",
                text = selo, showarrow = FALSE,
                font = list(size = 11, color = COR_PRIMARIA),
                bgcolor = "rgba(255,255,255,0.96)", bordercolor = "#CBD5E1", borderwidth = 1, borderpad = 4
              )
            ),
            xaxis = list(title = list(text = "<b>Tempo até o registro (anos)</b>", font = list(size = 11.5, color = COR_TEXTO)), showline = TRUE, linecolor = COR_EIXO),
            yaxis = list(title = list(text = "<b>Pontuação na Escala Greyson</b>", font = list(size = 11.5, color = COR_TEXTO)), showline = TRUE, linecolor = COR_EIXO),
            margin = list(l = 54, r = 16, t = 18, b = 46),
            paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
          )
      }
      plotly_limpo(p)
    })

    output$plot_length <- renderPlotly({
      df <- d3() |> filter(!is.na(narrative_length), narrative_length > 0)
      validate(need(nrow(df) >= 3, "Poucos relatos válidos neste recorte."))

      c_res <- calc_cor(df$narrative_length, df$greyson_score, input$metodo)
      simb  <- ifelse(input$metodo == "spearman", "ρ", "r")
      selo  <- sprintf("<b>%s = %s | p = %s (n=%d)</b>", simb, fmt_dec(c_res$est, 0.001), fmt_pval(c_res$p), c_res$n)

      if (!identical(input$modo, "densidade")) {
        df_f <- df |>
          mutate(
            faixa = cut(
              narrative_length,
              breaks = c(-Inf, 1000, 3000, 7000, 15000, Inf),
              labels = c("Até 1 mil", "1 a 3 mil", "3 a 7 mil", "7 a 15 mil", "Mais de 15 mil"),
              right = TRUE
            )
          ) |>
          filter(!is.na(faixa)) |>
          mutate(faixa = droplevels(faixa))

        res_f <- df_f |>
          group_by(faixa) |>
          summarise(
            n = n(),
            media = mean(greyson_score, na.rm = TRUE),
            med = median(greyson_score, na.rm = TRUE),
            pct_val = 100 * mean(greyson_score >= 7, na.rm = TRUE),
            .groups = "drop"
          ) |>
          arrange(faixa) |>
          mutate(lbl = paste0(as.character(faixa), "<br>(n=", n, ")"))

        p <- desenhar_faixas_greyson(
          df_f = df_f, res_f = res_f,
          titulo_x = "Faixa de extensão do relato (caracteres)",
          selo = selo, cor_barra = COR_VERDE,
          modo_vis = input$modo, status_filtro = input$status
        )
      } else {
        df_log <- df |> mutate(log_len = log10(narrative_length))
        xs <- seq(min(df_log$log_len), max(df_log$log_len), length.out = 50)
        ys <- predict(lm(greyson_score ~ log_len, data = df_log), newdata = data.frame(log_len = xs))

        p <- plot_ly() |>
          add_histogram2d(
            data = df_log,
            x = ~log_len, y = ~greyson_score,
            nbinsx = 18, nbinsy = 14,
            colorscale = list(c(0, "#F8FAFC"), c(0.15, "#A7F3D0"), c(0.55, "#059669"), c(1, "#064E3B")),
            colorbar = list(title = "Relatos", thickness = 12, len = 0.78),
            hovertemplate = "Log10 caracteres: %{x:.2f}<br>Greyson: %{y:.0f}<br><b>Concentração: %{z} relatos</b><extra></extra>"
          ) |>
          add_lines(
            x = xs, y = ys, name = "Tendência",
            line = list(color = COR_VERMELHO, width = 3),
            hoverinfo = "none"
          ) |>
          layout(
            showlegend = FALSE,
            annotations = list(
              list(
                x = 0.98, y = 0.97, xref = "paper", yref = "paper",
                xanchor = "right", yanchor = "top",
                text = selo, showarrow = FALSE,
                font = list(size = 11, color = COR_PRIMARIA),
                bgcolor = "rgba(255,255,255,0.96)", bordercolor = "#CBD5E1", borderwidth = 1, borderpad = 4
              )
            ),
            xaxis = list(
              title = list(text = "<b>Extensão do relato (caracteres — escala logarítmica)</b>", font = list(size = 11.5, color = COR_TEXTO)),
              tickvals = c(2.5, 3, 3.5, 4, 4.5),
              ticktext = c("300", "1 mil", "3 mil", "10 mil", "30 mil"),
              showline = TRUE, linecolor = COR_EIXO
            ),
            yaxis = list(title = list(text = "<b>Pontuação na Escala Greyson</b>", font = list(size = 11.5, color = COR_TEXTO)), showline = TRUE, linecolor = COR_EIXO),
            margin = list(l = 54, r = 16, t = 18, b = 46),
            paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
          )
      }
      plotly_limpo(p)
    })

    output$tabela <- renderDT({
      df <- d3()
      m  <- input$metodo
      pares <- list(
        list(nome = "Tempo até o Registro (anos) × Escala Greyson",  x = df$interval_anos,    y = df$greyson_score),
        list(nome = "Extensão do Relato × Escala Greyson",           x = df$narrative_length, y = df$greyson_score),
        list(nome = "Nº de Fenômenos × Escala Greyson",              x = df$n_ai,             y = df$greyson_score),
        list(nome = "Extensão do Relato × Nº de Fenômenos",          x = df$narrative_length, y = df$n_ai),
        list(nome = "Tempo até o Registro (anos) × Extensão",        x = df$interval_anos,    y = df$narrative_length)
      )

      tab <- bind_rows(lapply(pares, function(item) {
        r <- calc_cor(item$x, item$y, m)
        interp <- case_when(
          is.na(r$p)        ~ "Insuficiente",
          r$p >= 0.05       ~ "Sem evidência estatística (p ≥ 0,05)",
          abs(r$est) < 0.20 ~ "Significativa, porém fraca",
          abs(r$est) < 0.40 ~ "Significativa e moderada",
          TRUE              ~ "Significativa e forte"
        )
        tibble(
          `Par de Variáveis` = item$nome,
          `Método` = str_to_title(m),
          `Válidos (n)` = r$n,
          `Coeficiente` = round(r$est, 4),
          `p-valor` = fmt_pval(r$p),
          `Interpretação Estatística` = interp
        )
      }))
      dt_padrao(tab, page_len = 6, dom = "t")
    })
  })
}
