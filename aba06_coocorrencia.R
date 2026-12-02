# ==============================================================================
# ABA 6: COOCORRÊNCIA ENTRE FENÔMENOS
# ==============================================================================

aba06_ui <- function(id) {
  ns <- NS(id)
  
  nav_panel(
    title = "6. Coocorrência",
    layout_sidebar(
      sidebar = sidebar(
        width = 264, open = "always",
        div(class = "sidebar-section-title", style = "margin-top:0;", "Métrica de Associação"),
        radioButtons(
          ns("metrica"), "Indicador na Matriz e no Ranking",
          choices = c(
            "Índice de Associação (Força vs. Acaso)" = "lift",
            "Coocorrência (% dos relatos)" = "pct",
            "Associação Binária (φ)" = "phi"
          ),
          selected = "lift"
        ),
        checkboxInput(
          ns("incluir_clinica"),
          "Incluir Morte Clínica (presente em ~90%)",
          value = FALSE
        ),
        radioButtons(
          ns("cat"), "Subgrupo de Relatos",
          choices = c("Todo o acervo" = "todas", "Apenas EQM Confirmada" = "nde", "Demais categorias" = "outras"),
          selected = "todas"
        ),
        sliderInput(
          ns("top_n"), "Quantidade de pares no ranking",
          min = 5, max = 15, value = 10, step = 1, ticks = FALSE
        ),
        uiOutput(ns("resumo"))
      ),
      
      div(
        class = "tab-banner",
        div(
          p(class = "tab-banner-title", "Combinações Frequentes entre Fenômenos"),
          p(class = "tab-banner-sub", "Mapeamento de elementos que aparecem juntos no mesmo relato acima da frequência esperada ao acaso.")
        )
      ),
      
      layout_columns(
        col_widths = c(6, 6), class = "mb-2", gap = "10px",
        card(
          full_screen = TRUE,
          card_header("Mapa de Associação entre Pares de Fenômenos"),
          card_body(plotlyOutput(ns("plot_heatmap"), height = ALTURA_G2))
        ),
        card(
          full_screen = TRUE,
          card_header("Pares com Maior Força de Associação"),
          card_body(plotlyOutput(ns("plot_pares"), height = ALTURA_G2))
        )
      ),
      
      card(
        card_header("Tabela Completa de Coocorrências por Par de Fenômenos"),
        card_body(DTOutput(ns("tabela")))
      )
    )
  )
}

aba06_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    d6_pares <- reactive({
      df <- dados_nde
      if (identical(input$cat, "nde")) {
        df <- df |> filter(category_grp == "EQM Confirmada")
      } else if (identical(input$cat, "outras")) {
        df <- df |> filter(category_grp != "EQM Confirmada")
      }
      
      cols <- if (isTRUE(input$incluir_clinica)) AI_COLS else setdiff(AI_COLS, "ai_clinical")
      N <- nrow(df)
      validate(need(N > 0, "Sem relatos no subgrupo selecionado."))
      
      grade_base <- expand.grid(var_a = cols, var_b = cols, stringsAsFactors = FALSE)
      grade <- bind_rows(lapply(seq_len(nrow(grade_base)), function(i) {
        va <- grade_base$var_a[i]
        vb <- grade_base$var_b[i]
        a  <- as.logical(df[[va]])
        b  <- as.logical(df[[vb]])
        na_cnt <- sum(a, na.rm = TRUE)
        nb_cnt <- sum(b, na.rm = TRUE)
        nab    <- sum(a & b, na.rm = TRUE)
        phi_v  <- if (va == vb) {
          1
        } else if (sd(as.integer(a), na.rm = TRUE) == 0 || sd(as.integer(b), na.rm = TRUE) == 0) {
          0
        } else {
          cor(as.integer(a), as.integer(b), use = "complete.obs")
        }
        tibble(
          var_a = va, var_b = vb,
          n_a = na_cnt, n_b = nb_cnt, n_ab = nab,
          pct_ab = 100 * nab / N,
          p_b_dado_a = ifelse(na_cnt > 0, 100 * nab / na_cnt, 0),
          lift = ifelse(na_cnt > 0 & nb_cnt > 0, (nab / N) / ((na_cnt / N) * (nb_cnt / N)), NA_real_),
          phi = phi_v,
          lbl_a = unname(AI_LABELS_CURTO[va]),
          lbl_b = unname(AI_LABELS_CURTO[vb]),
          nome_a = unname(AI_LABELS[va]),
          nome_b = unname(AI_LABELS[vb])
        )
      }))
      
      pares_unicos <- grade |>
        filter(match(var_a, cols) < match(var_b, cols)) |>
        mutate(
          par_lbl = paste0(lbl_a, " + ", lbl_b),
          par_completo = paste0(nome_a, " + ", nome_b),
          val_metrica = case_when(
            input$metrica == "lift" ~ lift,
            input$metrica == "pct"  ~ pct_ab,
            TRUE                    ~ phi
          )
        )
      
      list(grade = grade, pares = pares_unicos, N = N, cols = cols)
    })
    
    output$resumo <- renderUI({
      res <- d6_pares()
      pares <- res$pares |> filter(n_ab > 0)
      top_freq <- pares |> arrange(desc(n_ab)) |> slice_head(n = 1)
      top_lift <- pares |> filter(n_ab >= 3) |> arrange(desc(lift)) |> slice_head(n = 1)
      
      div(
        class = "sidebar-summary",
        tags$div(style = "font-weight:800; color:#0F2942; margin-bottom:3px;", "ASSOCIAÇÕES EM DESTAQUE"),
        tags$div("Relatos analisados: ", tags$strong(fmt_int(res$N))),
        tags$div(
          "Par mais frequente: ",
          tags$strong(ifelse(nrow(top_freq) == 0, "—", sprintf("%s (%d | %.1f%%)", top_freq$par_lbl, top_freq$n_ab, top_freq$pct_ab)))
        ),
        tags$div(
          "Maior associação (n ≥ 3): ",
          tags$strong(ifelse(nrow(top_lift) == 0, "—", sprintf("%s (%.2fx)", top_lift$par_lbl, top_lift$lift)))
        ),
        div(class = "sidebar-note", "Valores acima de 1,00x indicam que os dois fenômenos surgem juntos com mais frequência do que o esperado ao acaso.")
      )
    })
    
    output$plot_heatmap <- renderPlotly({
      res <- d6_pares()
      escopo_txt <- if (identical(input$cat, "todas")) "do acervo" else "do subgrupo"
      tam_fonte <- if (isTRUE(input$incluir_clinica)) 9.2 else 10.5
      
      g <- res$grade |>
        mutate(
          val = case_when(
            var_a == var_b          ~ NA_real_,
            input$metrica == "lift" ~ lift,
            input$metrica == "pct"  ~ pct_ab,
            TRUE                    ~ phi
          ),
          txt = case_when(
            var_a == var_b          ~ "—",
            input$metrica == "lift" ~ sprintf("%.2fx", lift),
            input$metrica == "pct"  ~ sprintf("%.1f%%", pct_ab),
            TRUE                    ~ sprintf("%.2f", phi)
          ),
          hover_txt = ifelse(
            var_a == var_b,
            paste0("<b>", nome_a, "</b><br>Mesmo fenômeno (diagonal)"),
            paste0(
              "<b>", nome_a, " × ", nome_b, "</b><br>",
              "Coocorrências: <b>", n_ab, "</b> (", sprintf("%.1f%%", pct_ab), " ", escopo_txt, ")<br>",
              "Força (vs. acaso): <b>", sprintf("%.2fx", lift), "</b> | φ = ", sprintf("%.2f", phi)
            )
          )
        )
      
      ord_lbl <- unname(AI_LABELS_CURTO[res$cols])
      v_max <- max(abs(g$val), na.rm = TRUE)
      lim_escuro <- if (identical(input$metrica, "phi")) v_max * 0.45 else max(g$val, na.rm = TRUE) * 0.50
      
      anots <- lapply(seq_len(nrow(g)), function(i) {
        eh_escuro <- !is.na(g$val[i]) && (
          if (identical(input$metrica, "phi")) abs(g$val[i]) >= lim_escuro else g$val[i] >= lim_escuro
        )
        list(
          x = g$lbl_a[i], y = g$lbl_b[i],
          text = paste0("<b>", g$txt[i], "</b>"),
          showarrow = FALSE,
          font = list(size = tam_fonte, color = ifelse(eh_escuro, "#FFFFFF", COR_TEXTO))
        )
      })
      
      cb_cfg <- list(
        thickness = 12,
        len = 0.82,
        ticksuffix = case_when(
          input$metrica == "lift" ~ "x",
          input$metrica == "pct"  ~ "%",
          TRUE                    ~ ""
        ),
        title = list(
          text = case_when(
            input$metrica == "lift" ~ "Força",
            input$metrica == "pct"  ~ "Cooc. (%)",
            TRUE                    ~ "Phi (φ)"
          ),
          font = list(size = 10.5, color = COR_TEXTO)
        )
      )
      
      p <- plot_ly(
        data = g,
        x = ~lbl_a, y = ~lbl_b, z = ~val,
        type = "heatmap",
        colorscale = if (identical(input$metrica, "phi")) {
          list(c(0, "#DC2626"), c(0.5, "#F8FAFC"), c(1, "#1D4ED8"))
        } else {
          list(c(0, "#F8FAFC"), c(0.42, "#38BDF8"), c(0.75, "#0284C7"), c(1, "#0F2942"))
        },
        zmid = if (identical(input$metrica, "phi")) 0 else NULL,
        colorbar = cb_cfg,
        customdata = ~hover_txt,
        hovertemplate = "%{customdata}<extra></extra>"
      ) |>
        layout(
          annotations = anots,
          xaxis = list(title = "", categoryorder = "array", categoryarray = as.list(ord_lbl), tickangle = -28, automargin = TRUE, tickfont = list(size = 10.2, color = COR_TEXTO)),
          yaxis = list(title = "", categoryorder = "array", categoryarray = as.list(rev(ord_lbl)), automargin = TRUE, tickfont = list(size = 10.2, color = COR_TEXTO)),
          margin = list(l = 12, r = 16, t = 14, b = 62),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })
    
    output$plot_pares <- renderPlotly({
      res <- d6_pares()
      escopo_txt <- if (identical(input$cat, "todas")) "do acervo" else "do subgrupo"
      
      top_p <- res$pares |>
        filter(n_ab > 0) |>
        arrange(desc(val_metrica), desc(n_ab)) |>
        slice_head(n = input$top_n) |>
        arrange(val_metrica)
      
      validate(need(nrow(top_p) > 0, "Nenhum par coocorrente encontrado."))
      
      lbl_txt <- case_when(
        input$metrica == "lift" ~ sprintf(" <b>%.2fx</b> (n=%d)", top_p$lift, top_p$n_ab),
        input$metrica == "pct"  ~ sprintf(" <b>%.1f%%</b> (n=%d)", top_p$pct_ab, top_p$n_ab),
        TRUE                    ~ sprintf(" <b>%.2f</b> (n=%d)", top_p$phi, top_p$n_ab)
      )
      
      cor_bar <- ifelse(top_p$val_metrica < 0, COR_VERMELHO, COR_VERDE)
      min_v <- min(top_p$val_metrica, na.rm = TRUE)
      max_v <- max(top_p$val_metrica, na.rm = TRUE)
      x_min <- if (min_v < 0) min_v * 1.38 else 0
      x_max <- max_v * 1.38
      
      p <- plot_ly(
        data = top_p,
        x = ~val_metrica, y = ~par_lbl,
        type = "bar", orientation = "h",
        marker = list(color = cor_bar, line = list(color = COR_PRIMARIA, width = 0.7)),
        text = lbl_txt,
        textposition = "outside", cliponaxis = FALSE,
        textfont = list(size = 10.8, color = COR_TEXTO),
        customdata = ~paste0(
          "<b>", par_completo, "</b><br>",
          nome_a, ": ", fmt_int(n_a), " | ", nome_b, ": ", fmt_int(n_b), "<br>",
          "Coocorrências: <b>", fmt_int(n_ab), "</b> (", sprintf("%.1f%%", pct_ab), " ", escopo_txt, ")<br>",
          "Força (vs. acaso): <b>", sprintf("%.2fx", lift), "</b> | Associação φ: <b>", sprintf("%.3f", phi), "</b>"
        ),
        hovertemplate = "%{customdata}<extra></extra>"
      ) |>
        layout(
          showlegend = FALSE,
          bargap = 0.24,
          xaxis = list(
            title = list(
              text = case_when(
                input$metrica == "lift" ~ "<b>Índice de Associação (vezes acima do acaso)</b>",
                input$metrica == "pct"  ~ "<b>Coocorrência (% dos relatos)</b>",
                TRUE                    ~ "<b>Associação Binária (φ)</b>"
              ),
              font = list(size = 11.5, color = COR_TEXTO)
            ),
            range = c(x_min, x_max),
            gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = TRUE
          ),
          yaxis = list(
            title = "", categoryorder = "array", categoryarray = as.list(top_p$par_lbl),
            automargin = TRUE, showgrid = FALSE, showline = TRUE, linecolor = COR_EIXO,
            tickfont = list(size = 10.8, color = COR_TEXTO)
          ),
          margin = list(l = 12, r = 76, t = 14, b = 46),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })
    
    output$tabela <- renderDT({
      tab <- d6_pares()$pares |>
        arrange(desc(val_metrica), desc(n_ab)) |>
        transmute(
          `Par de Fenômenos` = par_completo,
          `Coocorrências (n)` = n_ab,
          `% do Subgrupo` = round(pct_ab, 2),
          `Prob. Condicional (%)` = round(p_b_dado_a, 1),
          `Força vs. Acaso (x)` = round(lift, 2),
          `Associação (φ)` = round(phi, 3)
        )
      dt_padrao(tab, page_len = 8)
    })
  })
}