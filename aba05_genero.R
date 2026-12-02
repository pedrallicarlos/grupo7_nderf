# ==============================================================================
# ABA 5: PERFIL DE GÊNERO (HALTERES / DIVERGENTE)
# ==============================================================================

aba05_ui <- function(id) {
  ns <- NS(id)
  
  nav_panel(
    title = "5. Perfil de Gênero",
    layout_sidebar(
      sidebar = sidebar(
        width = 264, open = "always",
        div(class = "sidebar-section-title", style = "margin-top:0;", "Visualização dos Fenômenos"),
        radioButtons(
          ns("tipo_graf"), "Formato da Comparação",
          choices = c(
            "Gráfico de Halteres (Contraste Direto)" = "halteres",
            "Diferença entre Gêneros (F − M)" = "divergente"
          ),
          selected = "halteres"
        ),
        sliderInput(
          ns("greyson"), "Faixa da Escala Greyson",
          min = 0, max = 27, value = c(0, 27), step = 1, ticks = FALSE
        ),
        checkboxGroupInput(
          ns("ai_sel"), "Fenômenos Exibidos",
          choices = setNames(AI_COLS, unname(AI_LABELS)),
          selected = AI_COLS
        ),
        checkboxInput(
          ns("sem_extremos"),
          "Recortar extremos (> P98) na extensão",
          value = TRUE
        ),
        uiOutput(ns("resumo"))
      ),
      
      div(
        class = "tab-banner",
        div(
          p(class = "tab-banner-title", "Diferenças e Padrões Fenomenológicos por Gênero"),
          p(class = "tab-banner-sub", "Contraste entre mulheres e homens na incidência de fenômenos, na composição das categorias e no detalhamento dos relatos.")
        )
      ),
      
      layout_columns(
        col_widths = c(7, 5), class = "mb-2", gap = "10px",
        card(
          full_screen = TRUE,
          card_header("Contraste de Fenômenos entre Mulheres e Homens"),
          card_body(plotlyOutput(ns("plot_ai_gen"), height = ALTURA_G2))
        ),
        card(
          full_screen = TRUE,
          card_header("Proporção das Categorias por Gênero (%)"),
          card_body(plotlyOutput(ns("plot_cat_gen"), height = ALTURA_G2))
        )
      ),
      
      layout_columns(
        col_widths = c(5, 7), gap = "10px",
        card(
          full_screen = TRUE,
          card_header("Extensão Narrativa por Gênero (Caracteres)"),
          card_body(plotlyOutput(ns("plot_len_gen"), height = "315px"))
        ),
        card(
          card_header("Comparação Estatística por Gênero (Teste Exato de Fisher)"),
          card_body(DTOutput(ns("tabela")))
        )
      )
    )
  )
}

aba05_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    d5 <- reactive({
      dados_nde |>
        filter(
          is.na(greyson_score) | (greyson_score >= input$greyson[1] & greyson_score <= input$greyson[2])
        )
    })
    
    output$resumo <- renderUI({
      df <- d5()
      f_df <- df |> filter(gender_lbl == "Feminino")
      m_df <- df |> filter(gender_lbl == "Masculino")
      
      div(
        class = "sidebar-summary",
        tags$div(style = "font-weight:800; color:#0F2942; margin-bottom:3px;", "PERFIL POR GÊNERO"),
        tags$div("Feminino: ", tags$strong(sprintf("%d (%.1f%%)", nrow(f_df), 100 * nrow(f_df) / max(1, nrow(df))))),
        tags$div("Masculino: ", tags$strong(sprintf("%d (%.1f%%)", nrow(m_df), 100 * nrow(m_df) / max(1, nrow(df))))),
        tags$div("Mediana car. (F vs M): ", tags$strong(paste0(fmt_int(median(f_df$narrative_length, na.rm = TRUE)), " vs ", fmt_int(median(m_df$narrative_length, na.rm = TRUE))))),
        tags$div("% EQM Conf. (F vs M): ", tags$strong(sprintf("%.1f%% vs %.1f%%", 100 * mean(f_df$category_grp == "EQM Confirmada"), 100 * mean(m_df$category_grp == "EQM Confirmada"))))
      )
    })
    
    output$plot_ai_gen <- renderPlotly({
      df <- d5()
      validate(
        need(nrow(df) > 0, "Sem relatos nessa faixa da Escala Greyson."),
        need(length(input$ai_sel) > 0, "Selecione ao menos um fenômeno na barra lateral.")
      )
      
      res <- dados_ai_long |>
        filter(entry_id %in% df$entry_id, ai_var %in% input$ai_sel) |>
        group_by(ai_var, ai_lbl, gender_lbl) |>
        summarise(
          n = sum(presente, na.rm = TRUE),
          tot_g = n(),
          pct = 100 * mean(presente, na.rm = TRUE),
          .groups = "drop"
        ) |>
        complete(
          nesting(ai_var, ai_lbl),
          gender_lbl = factor(c("Feminino", "Masculino"), levels = c("Feminino", "Masculino")),
          fill = list(n = 0, tot_g = 0, pct = 0)
        )
      
      wide <- res |>
        pivot_wider(
          id_cols = c(ai_var, ai_lbl),
          names_from = gender_lbl,
          values_from = c(n, tot_g, pct),
          values_fill = 0
        ) |>
        mutate(
          diff     = pct_Feminino - pct_Masculino,
          media_g  = (pct_Feminino + pct_Masculino) / 2,
          cor_dom  = ifelse(diff >= 0, CORES_GENERO[["Feminino"]], CORES_GENERO[["Masculino"]]),
          lado_dom = ifelse(abs(diff) < 0.05, "Empate", ifelse(diff > 0, "F", "M"))
        )
      
      if (identical(input$tipo_graf, "halteres")) {
        max_pct <- max(wide$pct_Feminino, wide$pct_Masculino, 20)
        offset_txt <- max_pct * 0.045
        
        wide <- wide |>
          arrange(media_g) |>
          mutate(
            x_txt = pmax(pct_Feminino, pct_Masculino) + offset_txt,
            txt_diff = ifelse(
              lado_dom == "Empate", "<b>0,0 p.p.</b>",
              sprintf("<b>+%.1f p.p. (%s)</b>", abs(diff), lado_dom)
            ),
            hover_seg = paste0(
              "<b>", ai_lbl, "</b><br>",
              "Feminino: <b>", sprintf("%.1f%%", pct_Feminino), "</b> (", n_Feminino, " de ", tot_g_Feminino, ")<br>",
              "Masculino: <b>", sprintf("%.1f%%", pct_Masculino), "</b> (", n_Masculino, " de ", tot_g_Masculino, ")<br>",
              "Diferença (F − M): <b>", sprintf("%+.1f p.p.", diff), "</b>"
            )
          )
        
        p <- plot_ly()
        for (i in seq_len(nrow(wide))) {
          p <- p |>
            add_segments(
              x = wide$pct_Masculino[i], xend = wide$pct_Feminino[i],
              y = as.character(wide$ai_lbl[i]), yend = as.character(wide$ai_lbl[i]),
              line = list(color = wide$cor_dom[i], width = 4),
              text = wide$hover_seg[i],
              hoverinfo = "text", showlegend = FALSE
            )
        }
        
        p <- p |>
          add_markers(
            data = wide, x = ~pct_Feminino, y = ~ai_lbl,
            name = "Feminino",
            marker = list(symbol = "circle", size = 13, color = CORES_GENERO[["Feminino"]], line = list(color = "#FFFFFF", width = 1.8)),
            text = ~paste0(
              "<b>", ai_lbl, " — Feminino</b><br>",
              "Prevalência: <b>", sprintf("%.1f%%", pct_Feminino), "</b> (", n_Feminino, " de ", tot_g_Feminino, ")<br>",
              "Diferença (F − M): <b>", sprintf("%+.1f p.p.", diff), "</b>"
            ),
            hoverinfo = "text"
          ) |>
          add_markers(
            data = wide, x = ~pct_Masculino, y = ~ai_lbl,
            name = "Masculino",
            marker = list(symbol = "diamond", size = 12, color = CORES_GENERO[["Masculino"]], line = list(color = "#FFFFFF", width = 1.8)),
            text = ~paste0(
              "<b>", ai_lbl, " — Masculino</b><br>",
              "Prevalência: <b>", sprintf("%.1f%%", pct_Masculino), "</b> (", n_Masculino, " de ", tot_g_Masculino, ")<br>",
              "Diferença (F − M): <b>", sprintf("%+.1f p.p.", diff), "</b>"
            ),
            hoverinfo = "text"
          ) |>
          add_text(
            data = wide, x = ~x_txt, y = ~ai_lbl, text = ~txt_diff,
            textposition = "middle right",
            cliponaxis = FALSE,
            textfont = list(size = 10.5, color = wide$cor_dom),
            showlegend = FALSE, hoverinfo = "none"
          ) |>
          layout(
            legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.13, yanchor = "top"),
            xaxis = list(
              title = list(text = "<b>Prevalência no respectivo gênero (%)</b>", font = list(size = 11.5, color = COR_TEXTO)),
              range = c(-max_pct * 0.04, max_pct * 1.32),
              ticksuffix = "%", gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
            ),
            yaxis = list(
              title = "", categoryorder = "array", categoryarray = as.list(as.character(wide$ai_lbl)),
              automargin = TRUE, showgrid = FALSE, showline = TRUE, linecolor = COR_EIXO,
              tickfont = list(size = 11, color = COR_TEXTO)
            ),
            margin = list(l = 10, r = 24, t = 38, b = 46),
            paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
          )
      } else {
        wide <- wide |> arrange(diff)
        lim_x <- max(abs(wide$diff), 5) * 1.45
        
        p <- plot_ly(
          data = wide,
          x = ~diff, y = ~ai_lbl,
          type = "bar", orientation = "h",
          marker = list(
            color = ~cor_dom,
            line = list(color = COR_PRIMARIA, width = 0.6)
          ),
          text = ~sprintf("<b>%+.1f p.p.</b>", diff),
          textposition = "outside", cliponaxis = FALSE,
          textfont = list(size = 10.8, color = COR_TEXTO),
          customdata = ~paste0(
            "<b>", ai_lbl, "</b><br>",
            "Feminino: <b>", sprintf("%.1f%%", pct_Feminino), "</b> (", n_Feminino, " de ", tot_g_Feminino, ")<br>",
            "Masculino: <b>", sprintf("%.1f%%", pct_Masculino), "</b> (", n_Masculino, " de ", tot_g_Masculino, ")<br>",
            "Diferença (F − M): <b>", sprintf("%+.1f p.p.", diff), "</b>"
          ),
          hovertemplate = "%{customdata}<extra></extra>"
        ) |>
          layout(
            showlegend = FALSE,
            annotations = list(
              list(x = 0.01, y = 1.13, xref = "paper", yref = "paper", xanchor = "left", text = "<b>← Predomínio Masculino</b>", showarrow = FALSE, font = list(size = 11, color = CORES_GENERO[["Masculino"]])),
              list(x = 0.99, y = 1.13, xref = "paper", yref = "paper", xanchor = "right", text = "<b>Predomínio Feminino →</b>", showarrow = FALSE, font = list(size = 11, color = CORES_GENERO[["Feminino"]]))
            ),
            xaxis = list(
              title = list(text = "<b>Diferença de prevalência: Feminino − Masculino (p.p.)</b>", font = list(size = 11.5, color = COR_TEXTO)),
              range = c(-lim_x, lim_x),
              gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO,
              zeroline = TRUE, zerolinecolor = COR_PRIMARIA, zerolinewidth = 2
            ),
            yaxis = list(
              title = "", categoryorder = "array", categoryarray = as.list(as.character(wide$ai_lbl)),
              automargin = TRUE, showgrid = FALSE, showline = TRUE, linecolor = COR_EIXO,
              tickfont = list(size = 11, color = COR_TEXTO)
            ),
            margin = list(l = 10, r = 28, t = 44, b = 46),
            paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
          )
      }
      plotly_limpo(p)
    })
    
    output$plot_cat_gen <- renderPlotly({
      df <- d5()
      validate(need(nrow(df) > 0, "Sem relatos nessa faixa."))
      
      res <- df |>
        count(gender_lbl, category_grp, name = "n") |>
        group_by(gender_lbl) |>
        mutate(
          tot_g = sum(n),
          pct = 100 * n / tot_g
        ) |>
        ungroup()
      
      p <- plot_ly(
        data = res,
        y = ~gender_lbl, x = ~pct,
        color = ~category_grp, colors = CORES_CATEGORIA,
        type = "bar", orientation = "h",
        marker = list(line = list(color = "#FFFFFF", width = 1.2)),
        text = ~ifelse(pct >= 8, sprintf("<b>%.1f%%</b>", pct), ""),
        textposition = "inside", insidetextanchor = "middle",
        textfont = list(color = "#FFFFFF", size = 11.5),
        customdata = ~paste0(n, " de ", tot_g, " relatos"),
        hovertemplate = "<b>%{y} — %{fullData.name}</b><br>Participação: <b>%{x:.1f}%</b> (%{customdata})<extra></extra>"
      ) |>
        layout(
          barmode = "stack",
          bargap = 0.35,
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.18, yanchor = "top", font = list(size = 10.5), title = list(text = "")),
          xaxis = list(
            title = list(text = "<b>Composição percentual (%)</b>", font = list(size = 11.5, color = COR_TEXTO)),
            range = c(0, 101), ticksuffix = "%",
            gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
          ),
          yaxis = list(
            title = "",
            categoryorder = "array", categoryarray = list("Masculino", "Feminino"),
            showline = TRUE, linecolor = COR_EIXO,
            tickfont = list(size = 12.5, color = COR_TEXTO)
          ),
          margin = list(l = 78, r = 14, t = 48, b = 46),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })
    
    output$plot_len_gen <- renderPlotly({
      df <- d5() |> filter(!is.na(narrative_length), narrative_length > 0)
      validate(need(nrow(df) > 0, "Sem relatos válidos."))
      
      if (isTRUE(input$sem_extremos)) {
        p98 <- quantile(df$narrative_length, 0.98, na.rm = TRUE)
        df_plot <- df |> filter(narrative_length <= p98)
      } else {
        df_plot <- df
      }
      
      res <- df_plot |>
        group_by(gender_lbl) |>
        summarise(
          n       = n(),
          min_val = min(narrative_length),
          q1      = quantile(narrative_length, 0.25),
          med     = median(narrative_length),
          q3      = quantile(narrative_length, 0.75),
          max_val = max(narrative_length),
          media   = mean(narrative_length),
          .groups = "drop"
        )
      
      p <- plot_ly() |>
        add_boxplot(
          data = df_plot,
          x = ~narrative_length, y = ~gender_lbl,
          color = ~gender_lbl, colors = CORES_GENERO,
          orientation = "h",
          boxpoints = "outliers",
          line = list(width = 2),
          showlegend = FALSE,
          hoverinfo = "skip"
        ) |>
        add_bars(
          data = res,
          x = ~(max_val - min_val), base = ~min_val, y = ~gender_lbl,
          orientation = "h",
          marker = list(color = "rgba(0,0,0,0)", line = list(width = 0)),
          text = NULL,
          showlegend = FALSE,
          customdata = ~paste0(
            "<b>", gender_lbl, "</b> (n = ", fmt_int(n), ")<br>",
            "Mediana: <b>", fmt_int(med), " car.</b><br>",
            "Q1 – Q3: ", fmt_int(q1), " – ", fmt_int(q3), "<br>",
            "Média: ", fmt_int(media), " car."
          ),
          hovertemplate = "%{customdata}<extra></extra>"
        ) |>
        add_markers(
          data = res, x = ~media, y = ~gender_lbl,
          name = "Média",
          marker = list(symbol = "diamond", size = 11, color = COR_AMBAR, line = list(color = COR_PRIMARIA, width = 1.4)),
          text = ~paste0(
            "<b>", gender_lbl, " — Média</b><br>",
            "Média: <b>", fmt_int(media), " car.</b><br>",
            "Mediana: ", fmt_int(med), " car."
          ),
          hoverinfo = "text"
        ) |>
        layout(
          barmode = "overlay",
          hovermode = "closest",
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.15, yanchor = "top"),
          xaxis = list(
            title = list(text = "<b>Extensão do relato (caracteres)</b>", font = list(size = 11.5, color = COR_TEXTO)),
            gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
          ),
          yaxis = list(
            title = "",
            categoryorder = "array", categoryarray = list("Masculino", "Feminino"),
            automargin = TRUE, showgrid = FALSE, showline = TRUE, linecolor = COR_EIXO,
            tickfont = list(size = 12, color = COR_TEXTO)
          ),
          margin = list(l = 12, r = 18, t = 34, b = 46),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })
    
    output$tabela <- renderDT({
      df <- d5()
      validate(need(length(input$ai_sel) > 0, "Selecione ao menos um fenômeno."))
      
      tab <- bind_rows(lapply(input$ai_sel, function(col) {
        f_v <- df[[col]][df$gender_lbl == "Feminino"]
        m_v <- df[[col]][df$gender_lbl == "Masculino"]
        nf  <- sum(f_v, na.rm = TRUE); pf <- ifelse(length(f_v) > 0, 100 * mean(f_v, na.rm = TRUE), 0)
        nm  <- sum(m_v, na.rm = TRUE); pm <- ifelse(length(m_v) > 0, 100 * mean(m_v, na.rm = TRUE), 0)
        dif <- round(pf - pm, 1)
        
        pval <- NA_real_
        if (length(f_v) > 0 && length(m_v) > 0) {
          mat <- matrix(c(nf, length(f_v) - nf, nm, length(m_v) - nm), nrow = 2)
          if (all(rowSums(mat) > 0) && all(colSums(mat) > 0)) {
            pval <- tryCatch(fisher.test(mat)$p.value, error = function(e) NA_real_)
          }
        }
        
        tibble(
          `Fenômeno` = AI_LABELS[[col]],
          `Fem. (n)` = nf,
          `Fem. (%)` = round(pf, 1),
          `Masc. (n)` = nm,
          `Masc. (%)` = round(pm, 1),
          `Dif. F − M (p.p.)` = ifelse(dif > 0, sprintf("+%.1f", dif), sprintf("%.1f", dif)),
          `p-valor (Fisher)` = fmt_pval(pval),
          `_ord` = abs(dif)
        )
      })) |>
        arrange(desc(`_ord`)) |>
        select(-`_ord`)
      
      dt_padrao(tab, page_len = 8, dom = "t")
    })
  })
}