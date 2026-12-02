# ==============================================================================
# ABA 7: ANÁLISE CRUZADA DOS FENÔMENOS
# ==============================================================================

aba07_ui <- function(id) {
  ns <- NS(id)

  nav_panel(
    title = "7. Fenômenos",
    layout_sidebar(
      sidebar = sidebar(
        width = 264, open = "always",
        div(class = "sidebar-section-title", style = "margin-top:0;", "Filtros Sociodemográficos"),
        checkboxGroupInput(
          ns("genero"), "Gênero",
          choices = c("Feminino", "Masculino"),
          selected = c("Feminino", "Masculino"),
          inline = TRUE
        ),
        selectizeInput(
          ns("idioma"), "Idioma do Relato",
          choices = IDIOMAS_DISPONIVEIS,
          selected = NULL,
          multiple = TRUE,
          options = list(placeholder = "Todos os idiomas (clique para filtrar)")
        ),
        selectizeInput(
          ns("pais"), "País de Origem",
          choices = PAISES_DISPONIVEIS,
          selected = NULL,
          multiple = TRUE,
          options = list(placeholder = "Todos os países (clique para filtrar)")
        ),
        tags$hr(style = "margin:4px 0; border-color:#94A3B8;"),
        radioButtons(
          ns("ordem"), "Ordenação dos Fenômenos",
          choices = c("Prevalência no recorte (%)" = "pct", "Desvio vs. Média Geral (p.p.)" = "diff"),
          selected = "pct"
        ),
        uiOutput(ns("resumo"))
      ),

      div(
        class = "tab-banner",
        div(
          p(class = "tab-banner-title", "Análise Cruzada dos Fenômenos por Perfil Sociodemográfico"),
          p(class = "tab-banner-sub", "Prevalência dos oito fenômenos no recorte filtrado comparada à linha de base do acervo completo.")
        )
      ),

      layout_columns(
        col_widths = c(7, 5), class = "mb-2", gap = "10px",
        card(
          full_screen = TRUE,
          card_header("Prevalência no Recorte vs. Referência Geral"),
          card_body(plotlyOutput(ns("plot_ai_filt"), height = ALTURA_G2))
        ),
        card(
          full_screen = TRUE,
          card_header("Complexidade: Fenômenos Simultâneos por Relato"),
          card_body(plotlyOutput(ns("plot_riqueza"), height = ALTURA_G2))
        )
      ),

      card(
        card_header("Comparativo entre o Recorte Filtrado e o Acervo Completo"),
        card_body(DTOutput(ns("tabela")))
      )
    )
  )
}

aba07_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    d7 <- reactive({
      validate(need(length(input$genero) > 0, "Selecione ao menos um gênero."))
      df <- dados_nde |> filter(as.character(gender_lbl) %in% input$genero)
      if (length(input$idioma) > 0) {
        df <- df |> filter(language_pt %in% input$idioma)
      }
      if (length(input$pais) > 0) {
        df <- df |> filter(country_pt %in% input$pais)
      }
      df
    })

    resumo_a7 <- reactive({
      df <- d7()
      validate(need(nrow(df) > 0, "Nenhum relato encontrado para essa combinação de filtros."))

      global_ref <- dados_ai_long |>
        group_by(ai_var, ai_lbl) |>
        summarise(pct_global = 100 * mean(presente, na.rm = TRUE), .groups = "drop")

      dados_ai_long |>
        filter(entry_id %in% df$entry_id) |>
        group_by(ai_var, ai_lbl) |>
        summarise(
          n = sum(presente, na.rm = TRUE),
          pct = 100 * mean(presente, na.rm = TRUE),
          med_greyson = ifelse(sum(presente) > 0, median(greyson_score[presente], na.rm = TRUE), NA_real_),
          med_len = ifelse(sum(presente) > 0, median(narrative_length[presente], na.rm = TRUE), NA_real_),
          .groups = "drop"
        ) |>
        left_join(global_ref, by = c("ai_var", "ai_lbl")) |>
        mutate(diff_pp = pct - pct_global)
    })

    output$resumo <- renderUI({
      df <- d7()
      div(
        class = "sidebar-summary",
        tags$div(style = "font-weight:800; color:#0F2942; margin-bottom:3px;", "RECORTE DE EXPERIÊNCIAS"),
        tags$div("Relatos no recorte: ", tags$strong(fmt_int(nrow(df)))),
        tags$div("Idiomas ativos: ", tags$strong(ifelse(length(input$idioma) == 0, "Todos", paste(input$idioma, collapse = ", ")))),
        tags$div("Países ativos: ", tags$strong(ifelse(length(input$pais) == 0, "Todos", paste(head(input$pais, 3), collapse = ", ")))),
        tags$div("Média de fenômenos/relato: ", tags$strong(fmt_dec(mean(df$n_ai, na.rm = TRUE), 0.01)))
      )
    })

    output$plot_ai_filt <- renderPlotly({
      res <- resumo_a7()
      res <- if (identical(input$ordem, "diff")) {
        res |> arrange(diff_pp)
      } else {
        res |> arrange(pct)
      }

      p <- plot_ly() |>
        add_bars(
          data = res,
          x = ~pct, y = ~ai_lbl, orientation = "h",
          name = "Recorte filtrado",
          marker = list(
            color = ifelse(res$diff_pp >= 0, COR_VERDE, COR_BARRA),
            line = list(color = COR_PRIMARIA, width = 0.7)
          ),
          text = ~sprintf(" <b>%.1f%%</b> (%+0.1f p.p.)", pct, diff_pp),
          textposition = "outside", cliponaxis = FALSE,
          textfont = list(size = 11, color = COR_TEXTO),
          customdata = ~paste0(
            "<b>", ai_lbl, "</b><br>",
            "No recorte: <b>", sprintf("%.1f%%", pct), "</b> (", n, " relatos)<br>",
            "Acervo geral: ", sprintf("%.1f%%", pct_global), " (desvio: ", sprintf("%+.1f p.p.", diff_pp), ")"
          ),
          hovertemplate = "%{customdata}<extra></extra>"
        ) |>
        add_markers(
          data = res,
          x = ~pct_global, y = ~ai_lbl,
          name = "Média geral do acervo",
          marker = list(symbol = "line-ns-open", size = 15, line = list(color = COR_VERMELHO, width = 3.2)),
          hovertemplate = "<b>%{y} — Média geral:</b> %{x:.1f}%<extra></extra>"
        ) |>
        layout(
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.12, yanchor = "top", title = list(text = "")),
          bargap = 0.24,
          xaxis = list(
            title = list(text = "<b>Prevalência (%)</b> — traço vermelho indica média geral", font = list(size = 11.5, color = COR_TEXTO)),
            range = c(0, max(max(res$pct, res$pct_global, na.rm = TRUE) * 1.30, 15)),
            ticksuffix = "%", gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
          ),
          yaxis = list(
            title = "", categoryorder = "array", categoryarray = as.list(as.character(res$ai_lbl)),
            automargin = TRUE, showgrid = FALSE, showline = TRUE, linecolor = COR_EIXO,
            tickfont = list(size = 11, color = COR_TEXTO)
          ),
          margin = list(l = 10, r = 86, t = 32, b = 44),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })

    output$plot_riqueza <- renderPlotly({
      df <- d7()
      validate(need(nrow(df) > 0, "Sem relatos no recorte."))

      res <- df |>
        count(n_ai, name = "n") |>
        complete(n_ai = 0:6, fill = list(n = 0)) |>
        mutate(pct = 100 * n / sum(n))

      p <- plot_ly(
        data = res,
        x = ~as.character(n_ai), y = ~pct,
        type = "bar",
        marker = list(color = COR_BARRA_DESTAQUE, line = list(color = COR_PRIMARIA, width = 0.8)),
        text = ~ifelse(n > 0, sprintf("<b>%.1f%%</b><br>(%d)", pct, n), ""),
        textposition = "outside", cliponaxis = FALSE,
        textfont = list(size = 10.8, color = COR_TEXTO),
        customdata = ~n,
        hovertemplate = "<b>%{x} fenômeno(s) simultâneo(s)</b><br>Relatos: %{customdata} (%{y:.1f}%)<extra></extra>"
      ) |>
        layout(
          showlegend = FALSE,
          xaxis = list(
            title = list(text = "<b>Nº de fenômenos identificados no mesmo relato</b>", font = list(size = 11.5, color = COR_TEXTO)),
            categoryorder = "array", categoryarray = as.list(as.character(0:6)),
            showline = TRUE, linecolor = COR_EIXO
          ),
          yaxis = list(
            title = list(text = "<b>Participação (%)</b>", font = list(size = 11.5, color = COR_TEXTO)),
            range = c(0, max(res$pct, 10) * 1.28), ticksuffix = "%",
            gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
          ),
          margin = list(l = 54, r = 14, t = 16, b = 44),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })

    output$tabela <- renderDT({
      tab <- resumo_a7() |>
        arrange(desc(pct)) |>
        transmute(
          `Fenômeno` = as.character(ai_lbl),
          `Ocorrências (n)` = n,
          `Recorte (%)` = round(pct, 1),
          `Acervo Geral (%)` = round(pct_global, 1),
          `Desvio (p.p.)` = round(diff_pp, 1),
          `Greyson Mediano` = round(med_greyson, 1),
          `Mediana Caracteres` = round(med_len, 0)
        )
      dt_padrao(tab, page_len = 8, dom = "t")
    })
  })
}
