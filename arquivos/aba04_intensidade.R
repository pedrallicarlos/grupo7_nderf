# ==============================================================================
# ABA 4: IMPACTO DOS FENÔMENOS NA ESCALA GREYSON & EXTENSÃO POR CATEGORIA
# ==============================================================================

aba04_ui <- function(id) {
  ns <- NS(id)

  nav_panel(
    title = "4. Intensidade",
    layout_sidebar(
      sidebar = sidebar(
        width = 264, open = "always",
        div(class = "sidebar-section-title", style = "margin-top:0;", "Indicador de Intensidade"),
        radioButtons(
          ns("metrica"), "Métrica no Contraste de Fenômenos",
          choices = c(
            "Pontuação Média (Greyson)" = "media",
            "Taxa de Validação (≥ 7, %)" = "pct",
            "Pontuação Mediana (Greyson)" = "med"
          ),
          selected = "media"
        ),
        sliderInput(
          ns("min_n"), "Mínimo de ocorrências por fenômeno",
          min = 1, max = 25, value = 3, step = 1, ticks = FALSE
        ),
        checkboxGroupInput(
          ns("genero"), "Filtrar por Gênero",
          choices = c("Feminino", "Masculino"),
          selected = c("Feminino", "Masculino"),
          inline = TRUE
        ),
        tags$hr(style = "margin:4px 0; border-color:#94A3B8;"),
        div(class = "sidebar-section-title", "Gráfico de Extensão"),
        checkboxInput(
          ns("sem_extremos"),
          "Recortar extremos (> P98) p/ melhor leitura",
          value = TRUE
        ),
        radioButtons(
          ns("tab_visao"), "Tabela Exibida Abaixo",
          choices = c("Impacto dos Fenômenos" = "ai", "Extensão por Categoria" = "cat"),
          selected = "ai"
        ),
        uiOutput(ns("resumo"))
      ),

      div(
        class = "tab-banner",
        div(
          p(class = "tab-banner-title", "Impacto dos Fenômenos na Escala Greyson e Extensão por Categoria"),
          p(class = "tab-banner-sub", "Comparação direta entre relatos com e sem cada fenômeno, e distribuição do detalhamento textual entre categorias.")
        )
      ),

      layout_columns(
        col_widths = c(6, 6), class = "mb-2", gap = "10px",
        card(
          full_screen = TRUE,
          card_header("Escala Greyson: Fenômeno Presente vs. Ausente"),
          card_body(plotlyOutput(ns("plot_greyson_ai"), height = ALTURA_G2))
        ),
        card(
          full_screen = TRUE,
          card_header("Extensão dos Relatos por Categoria (Distribuição e Mediana)"),
          card_body(plotlyOutput(ns("plot_len_cat"), height = ALTURA_G2))
        )
      ),

      card(
        card_header("Tabela Comparativa dos Indicadores por Grupo"),
        card_body(DTOutput(ns("tabela")))
      )
    )
  )
}

aba04_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    d4 <- reactive({
      validate(need(length(input$genero) > 0, "Selecione ao menos um gênero."))
      dados_nde |> filter(as.character(gender_lbl) %in% input$genero)
    })

    resumo_ai <- reactive({
      df <- d4() |> filter(!is.na(greyson_score))
      validate(need(nrow(df) > 0, "Sem relatos válidos neste recorte."))

      bind_rows(lapply(AI_COLS, function(col) {
        pres  <- as.logical(df[[col]])
        g_sim <- df$greyson_score[pres]
        g_nao <- df$greyson_score[!pres]
        tibble(
          ai_var    = col,
          ai_lbl    = AI_LABELS[[col]],
          n_sim     = length(g_sim),
          n_nao     = length(g_nao),
          media_sim = ifelse(length(g_sim) > 0, mean(g_sim), NA_real_),
          media_nao = ifelse(length(g_nao) > 0, mean(g_nao), NA_real_),
          med_sim   = ifelse(length(g_sim) > 0, median(g_sim), NA_real_),
          med_nao   = ifelse(length(g_nao) > 0, median(g_nao), NA_real_),
          pct_sim   = ifelse(length(g_sim) > 0, 100 * mean(g_sim >= 7), NA_real_),
          pct_nao   = ifelse(length(g_nao) > 0, 100 * mean(g_nao >= 7), NA_real_)
        )
      })) |>
        filter(n_sim >= input$min_n, n_nao >= 1) |>
        mutate(
          val_sim = case_when(
            input$metrica == "media" ~ media_sim,
            input$metrica == "pct"   ~ pct_sim,
            TRUE                     ~ med_sim
          ),
          val_nao = case_when(
            input$metrica == "media" ~ media_nao,
            input$metrica == "pct"   ~ pct_nao,
            TRUE                     ~ med_nao
          ),
          diff = val_sim - val_nao,
          lbl  = paste0(ai_lbl, " (n=", n_sim, ")")
        ) |>
        arrange(val_sim, diff)
    })

    resumo_cat <- reactive({
      df <- d4() |> filter(!is.na(narrative_length))
      df |>
        group_by(category_grp) |>
        summarise(
          n       = n(),
          med     = median(narrative_length),
          q1      = quantile(narrative_length, 0.25),
          q3      = quantile(narrative_length, 0.75),
          media   = mean(narrative_length),
          pct_val = 100 * mean(is_valid_nde, na.rm = TRUE),
          .groups = "drop"
        ) |>
        arrange(med)
    })

    output$resumo <- renderUI({
      r_ai    <- resumo_ai()
      r_cat   <- resumo_cat()
      top_ai  <- if (nrow(r_ai) > 0) tail(r_ai, 1) else NULL
      top_cat <- if (nrow(r_cat) > 0) tail(r_cat, 1) else NULL
      unid    <- ifelse(input$metrica == "pct", "%", " pts")

      div(
        class = "sidebar-summary",
        tags$div(style = "font-weight:800; color:#0F2942; margin-bottom:3px;", "DESTAQUES DA COMPARAÇÃO"),
        tags$div(
          "Maior intensidade: ",
          tags$strong(ifelse(is.null(top_ai), "—", sprintf("%s (%.1f%s)", top_ai$ai_lbl, top_ai$val_sim, unid)))
        ),
        tags$div(
          "Categoria mais longa: ",
          tags$strong(ifelse(is.null(top_cat), "—", sprintf("%s (%s car.)", as.character(top_cat$category_grp), fmt_int(top_cat$med))))
        ),
        div(class = "sidebar-note", "Segmentos em verde indicam que a presença do fenômeno eleva a pontuação em relação aos relatos sem o fenômeno.")
      )
    })

    output$plot_greyson_ai <- renderPlotly({
      res <- resumo_ai()
      validate(need(nrow(res) > 0, "Nenhum fenômeno atinge o mínimo de ocorrências selecionado."))

      eh_pct <- identical(input$metrica, "pct")
      unid   <- ifelse(eh_pct, " p.p.", " pts")
      res <- res |>
        mutate(
          x_txt    = pmax(val_sim, val_nao) + max(val_sim, val_nao, 2) * 0.04,
          txt_diff = sprintf("<b>%+.1f%s</b>", diff, unid),
          cor_seg  = ifelse(diff >= 0, COR_VERDE, COR_VERMELHO)
        )

      p <- plot_ly()
      for (i in seq_len(nrow(res))) {
        p <- p |>
          add_segments(
            x = res$val_nao[i], xend = res$val_sim[i],
            y = res$lbl[i], yend = res$lbl[i],
            line = list(color = res$cor_seg[i], width = 4.2),
            hoverinfo = "none", showlegend = FALSE
          )
      }

      p <- p |>
        add_markers(
          data = res, x = ~val_nao, y = ~lbl,
          name = "Sem o fenômeno",
          marker = list(size = 11, color = COR_CINZA, line = list(color = "#FFFFFF", width = 1.6)),
          text = ~paste0(
            "<b>", ai_lbl, " — Ausente</b> (n=", n_nao, ")<br>",
            "Média Greyson: ", sprintf("%.2f", media_nao), " | Mediana: ", sprintf("%.1f", med_nao), "<br>",
            "Taxa ≥ 7: ", sprintf("%.1f%%", pct_nao)
          ),
          hoverinfo = "text"
        ) |>
        add_markers(
          data = res, x = ~val_sim, y = ~lbl,
          name = "Com o fenômeno",
          marker = list(size = 13, color = COR_BARRA_DESTAQUE, line = list(color = "#FFFFFF", width = 1.8)),
          text = ~paste0(
            "<b>", ai_lbl, " — Presente</b> (n=", n_sim, ")<br>",
            "Média Greyson: <b>", sprintf("%.2f", media_sim), "</b> | Mediana: ", sprintf("%.1f", med_sim), "<br>",
            "Taxa ≥ 7: <b>", sprintf("%.1f%%", pct_sim), "</b><br>",
            "Diferença: <b>", sprintf("%+.1f%s", diff, unid), "</b>"
          ),
          hoverinfo = "text"
        ) |>
        add_text(
          data = res, x = ~x_txt, y = ~lbl, text = ~txt_diff,
          textposition = "middle right",
          textfont = list(size = 11, color = res$cor_seg),
          showlegend = FALSE, hoverinfo = "none"
        ) |>
        layout(
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.12, yanchor = "top"),
          xaxis = list(
            title = list(
              text = case_when(
                input$metrica == "media" ~ "<b>Pontuação Média na Escala Greyson</b>",
                input$metrica == "pct"   ~ "<b>Taxa de EQM Validada — Greyson ≥ 7 (%)</b>",
                TRUE                     ~ "<b>Pontuação Mediana na Escala Greyson</b>"
              ),
              font = list(size = 11.5, color = COR_TEXTO)
            ),
            range = c(0, max(res$val_sim, res$val_nao, 4) * 1.30),
            ticksuffix = ifelse(eh_pct, "%", ""),
            gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
          ),
          yaxis = list(
            title = "", categoryorder = "array", categoryarray = as.list(res$lbl),
            automargin = TRUE, showgrid = FALSE, showline = TRUE, linecolor = COR_EIXO,
            tickfont = list(size = 11, color = COR_TEXTO)
          ),
          margin = list(l = 10, r = 24, t = 34, b = 46),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })

    output$plot_len_cat <- renderPlotly({
      df <- d4() |> filter(!is.na(narrative_length), narrative_length > 0)
      validate(need(nrow(df) > 0, "Sem relatos válidos neste recorte."))

      res <- resumo_cat()
      med_geral <- median(df$narrative_length, na.rm = TRUE)

      if (isTRUE(input$sem_extremos)) {
        lim_p98 <- quantile(df$narrative_length, 0.98, na.rm = TRUE)
        df_plot <- df |> filter(narrative_length <= lim_p98)
      } else {
        df_plot <- df
      }

      df_plot <- df_plot |>
        mutate(category_grp = factor(category_grp, levels = as.character(res$category_grp)))

      anots <- lapply(seq_len(nrow(res)), function(i) {
        list(
          x = 0.99, y = as.character(res$category_grp[i]),
          xref = "paper", yref = "y",
          xanchor = "right", yanchor = "middle",
          text = paste0("<b>Med: ", fmt_int(res$med[i]), "</b> (n=", res$n[i], ")"),
          showarrow = FALSE,
          font = list(size = 10.5, color = COR_PRIMARIA),
          bgcolor = "rgba(255,255,255,0.92)", bordercolor = "#CBD5E1", borderwidth = 1, borderpad = 2
        )
      })

      p <- plot_ly(
        data = df_plot,
        x = ~narrative_length, y = ~category_grp,
        color = ~category_grp, colors = CORES_CATEGORIA,
        type = "box", orientation = "h",
        boxpoints = "outliers",
        boxmean = TRUE,
        line = list(width = 2),
        hovertemplate = "<b>%{y}</b><br>Caracteres: %{x:,.0f}<extra></extra>"
      ) |>
        layout(
          showlegend = FALSE,
          shapes = list(
            list(
              type = "line", x0 = med_geral, x1 = med_geral, y0 = 0, y1 = 1, yref = "paper",
              line = list(color = COR_VERMELHO, width = 2, dash = "dash")
            )
          ),
          annotations = c(
            anots,
            list(
              list(
                x = med_geral, y = 1.04, yref = "paper", xanchor = "center",
                text = paste0("<b>Mediana geral: ", fmt_int(med_geral), "</b>"),
                showarrow = FALSE, font = list(size = 10.5, color = COR_VERMELHO),
                bgcolor = "rgba(255,255,255,0.92)"
              )
            )
          ),
          xaxis = list(
            title = list(text = "<b>Extensão do relato (caracteres)</b>", font = list(size = 11.5, color = COR_TEXTO)),
            range = c(0, max(df_plot$narrative_length, na.rm = TRUE) * 1.24),
            gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
          ),
          yaxis = list(
            title = "", categoryorder = "array", categoryarray = as.list(as.character(res$category_grp)),
            automargin = TRUE, showgrid = FALSE, showline = TRUE, linecolor = COR_EIXO,
            tickfont = list(size = 11.5, color = COR_TEXTO)
          ),
          margin = list(l = 10, r = 16, t = 28, b = 46),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })

    output$tabela <- renderDT({
      if (identical(input$tab_visao, "ai")) {
        tab <- resumo_ai() |>
          arrange(desc(media_sim)) |>
          transmute(
            `Fenômeno` = ai_lbl,
            `Presente (n)` = n_sim,
            `Média (Presente)` = round(media_sim, 2),
            `Média (Ausente)` = round(media_nao, 2),
            `Impacto (pts)` = round(media_sim - media_nao, 2),
            `% ≥ 7 (Presente)` = round(pct_sim, 1),
            `% ≥ 7 (Ausente)` = round(pct_nao, 1)
          )
      } else {
        tab <- resumo_cat() |>
          arrange(desc(med)) |>
          transmute(
            `Categoria` = as.character(category_grp),
            `Relatos (n)` = n,
            `Mediana (car.)` = round(med, 0),
            `Intervalo Q1–Q3` = paste0(fmt_int(q1), " – ", fmt_int(q3)),
            `Média (car.)` = round(media, 0),
            `% Greyson ≥ 7` = round(pct_val, 1)
          )
      }
      dt_padrao(tab, page_len = 8, dom = "tip")
    })
  })
}
