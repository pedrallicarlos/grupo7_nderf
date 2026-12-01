# ==============================================================================
# ABA 1: VISÃO GERAL DO ACERVO
# ==============================================================================

aba01_ui <- function(id) {
  ns <- NS(id)

  nav_panel(
    title = "1. Visão Geral",
    layout_sidebar(
      sidebar = sidebar(
        width = 264, open = "always",
        div(class = "sidebar-section-title", style = "margin-top:0;", "Filtros do Recorte"),
        checkboxGroupInput(
          ns("genero"), "Gênero do Relatante",
          choices = c("Feminino", "Masculino"),
          selected = c("Feminino", "Masculino"),
          inline = TRUE
        ),
        checkboxGroupInput(
          ns("categoria"), "Categoria do Relato",
          choices = levels(dados_nde$category_grp),
          selected = levels(dados_nde$category_grp)
        ),
        tags$hr(style = "margin:4px 0; border-color:#94A3B8;"),
        div(class = "sidebar-section-title", "Ajuste das Distribuições"),
        radioButtons(
          ns("escala"), "Escala da Extensão Textual",
          choices = c("Linear" = "linear", "Logarítmica (Log10)" = "log"),
          selected = "log",
          inline = FALSE
        ),
        checkboxInput(
          ns("sem_outliers"),
          "Ocultar valores extremos (acima de P99)",
          value = FALSE
        ),
        uiOutput(ns("resumo"))
      ),

      div(
        class = "tab-banner",
        div(
          p(class = "tab-banner-title", "Visão Geral do Acervo de Experiências de Quase-Morte"),
          p(class = "tab-banner-sub", "Frequência dos fenômenos identificados, composição por categoria e gênero, extensão narrativa e tempo até o registro.")
        )
      ),

      layout_columns(
        col_widths = c(7, 5), class = "mb-2", gap = "10px",
        card(
          full_screen = TRUE,
          card_header("Frequência dos Fenômenos Identificados nos Relatos"),
          card_body(plotlyOutput(ns("plot_ai"), height = ALTURA_G1))
        ),
        card(
          full_screen = TRUE,
          card_header(
            class = "header-inline-ctrl",
            tags$span("Composição do Acervo"),
            radioButtons(
              ns("cat_visao"), NULL,
              choices = c("Categoria × Gênero" = "cat", "Apenas Gênero" = "gen"),
              selected = "cat", inline = TRUE
            )
          ),
          card_body(plotlyOutput(ns("plot_cat"), height = ALTURA_G1))
        )
      ),

      layout_columns(
        col_widths = c(6, 6), class = "mb-2", gap = "10px",
        card(
          full_screen = TRUE,
          card_header("Dispersão da Extensão dos Relatos por Categoria"),
          card_body(plotlyOutput(ns("plot_box_len"), height = "320px"))
        ),
        card(
          full_screen = TRUE,
          card_header("Tempo Decorrido entre a Experiência e o Registro (Anos)"),
          card_body(plotlyOutput(ns("plot_box_int"), height = "320px"))
        )
      ),

      card(
        card_header("Resumo Estatístico das Variáveis Numéricas"),
        card_body(DTOutput(ns("tabela")))
      )
    )
  )
}

aba01_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    d1 <- reactive({
      validate(
        need(length(input$genero) > 0, "Selecione ao menos um gênero na barra lateral."),
        need(length(input$categoria) > 0, "Selecione ao menos uma categoria na barra lateral.")
      )
      dados_nde |>
        filter(
          as.character(gender_lbl) %in% input$genero,
          as.character(category_grp) %in% input$categoria
        )
    })

    output$resumo <- renderUI({
      df <- d1()
      n_tot   <- nrow(df)
      pct_val <- 100 * mean(df$is_valid_nde, na.rm = TRUE)
      med_len <- median(df$narrative_length, na.rm = TRUE)
      n_int   <- sum(!is.na(df$interval_anos))
      med_int <- ifelse(n_int > 0, median(df$interval_anos, na.rm = TRUE), NA_real_)

      div(
        class = "sidebar-summary",
        tags$div(style = "font-weight:800; color:#0F2942; margin-bottom:3px;", "RESUMO DO RECORTE"),
        tags$div("Relatos filtrados: ", tags$strong(fmt_int(n_tot))),
        tags$div("EQM validada (≥ 7): ", tags$strong(fmt_pct(pct_val))),
        tags$div("Mediana de extensão: ", tags$strong(paste0(fmt_int(med_len), " car."))),
        tags$div("Mediana de espera: ", tags$strong(ifelse(is.na(med_int), "—", paste0(fmt_dec(med_int), " anos")))),
        div(class = "sidebar-note", sprintf("Obs.: %d relatos possuem datas válidas de ocorrência e registro.", n_int))
      )
    })

    output$plot_ai <- renderPlotly({
      df <- d1()
      validate(need(nrow(df) > 0, "Sem relatos para os filtros selecionados."))

      res <- dados_ai_long |>
        filter(entry_id %in% df$entry_id) |>
        group_by(ai_var, ai_lbl) |>
        summarise(
          n = sum(presente, na.rm = TRUE),
          pct = 100 * mean(presente, na.rm = TRUE),
          .groups = "drop"
        ) |>
        arrange(pct)

      cores_bar <- ifelse(res$pct == max(res$pct), COR_BARRA_DESTAQUE, COR_BARRA)

      p <- plot_ly(
        data = res,
        x = ~pct,
        y = ~ai_lbl,
        type = "bar",
        orientation = "h",
        marker = list(
          color = cores_bar,
          line = list(color = COR_PRIMARIA, width = 0.8)
        ),
        text = ~sprintf(" <b>%.1f%%</b> (%d)", pct, n),
        textposition = "outside",
        cliponaxis = FALSE,
        textfont = list(size = 11.5, color = COR_TEXTO),
        hovertemplate = "<b>%{y}</b><br>Prevalência: <b>%{x:.1f}%</b><br>Ocorrências: %{customdata}<extra></extra>",
        customdata = ~n
      ) |>
        layout(
          showlegend = FALSE,
          bargap = 0.24,
          xaxis = list(
            title = list(text = "<b>Prevalência nos relatos (%)</b>", font = list(size = 12, color = COR_TEXTO)),
            range = c(0, max(res$pct, 10) * 1.24),
            ticksuffix = "%",
            gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
          ),
          yaxis = list(
            title = "",
            categoryorder = "array", categoryarray = as.list(as.character(res$ai_lbl)),
            automargin = TRUE, showgrid = FALSE, showline = TRUE, linecolor = COR_EIXO,
            tickfont = list(size = 11.5, color = COR_TEXTO)
          ),
          margin = list(l = 10, r = 68, t = 8, b = 42),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })

    output$plot_cat <- renderPlotly({
      df <- d1()
      validate(need(nrow(df) > 0, "Sem relatos para os filtros selecionados."))

      if (identical(input$cat_visao, "gen")) {
        res <- df |>
          count(gender_lbl, name = "n") |>
          mutate(pct = 100 * n / sum(n))

        p <- plot_ly(
          data = res,
          x = ~gender_lbl, y = ~n,
          color = ~gender_lbl, colors = CORES_GENERO,
          type = "bar",
          marker = list(line = list(color = "#FFFFFF", width = 1)),
          text = ~sprintf("<b>%d</b> (%.1f%%)", n, pct),
          textposition = "outside",
          cliponaxis = FALSE,
          textfont = list(size = 12, color = COR_TEXTO),
          hovertemplate = "<b>%{x}</b><br>Relatos: %{y}<br>Participação: %{customdata:.1f}%<extra></extra>",
          customdata = ~pct
        ) |>
          layout(
            showlegend = FALSE,
            xaxis = list(
              title = "",
              categoryorder = "array", categoryarray = list("Feminino", "Masculino"),
              showline = TRUE, linecolor = COR_EIXO, tickfont = list(size = 12, color = COR_TEXTO)
            ),
            yaxis = list(
              title = list(text = "<b>Quantidade de relatos</b>", font = list(size = 12, color = COR_TEXTO)),
              range = c(0, max(res$n) * 1.22),
              gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
            ),
            margin = list(l = 56, r = 18, t = 18, b = 38),
            paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
          )
      } else {
        res <- df |>
          count(category_grp, gender_lbl, name = "n") |>
          group_by(category_grp) |>
          mutate(tot = sum(n), pct_cat = 100 * n / tot) |>
          ungroup()

        p <- plot_ly(
          data = res,
          x = ~category_grp, y = ~n,
          color = ~gender_lbl, colors = CORES_GENERO,
          type = "bar",
          marker = list(line = list(color = "#FFFFFF", width = 1)),
          text = ~ifelse(n >= 18, paste0("<b>", n, "</b>"), ""),
          textposition = "inside",
          textfont = list(color = "#FFFFFF", size = 11.5),
          customdata = ~pct_cat,
          hovertemplate = "<b>%{x} — %{fullData.name}</b><br>Relatos: %{y}<br>Fatia na categoria: %{customdata:.1f}%<extra></extra>"
        ) |>
          layout(
            barmode = "stack",
            legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.12, yanchor = "top", title = list(text = "")),
            xaxis = list(
              title = "",
              categoryorder = "array", categoryarray = as.list(levels(dados_nde$category_grp)),
              tickangle = -14, automargin = TRUE, showline = TRUE, linecolor = COR_EIXO,
              tickfont = list(size = 11, color = COR_TEXTO)
            ),
            yaxis = list(
              title = list(text = "<b>Quantidade de relatos</b>", font = list(size = 12, color = COR_TEXTO)),
              gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
            ),
            margin = list(l = 56, r = 16, t = 34, b = 48),
            paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
          )
      }
      plotly_limpo(p)
    })

    output$plot_box_len <- renderPlotly({
      df <- d1() |> filter(!is.na(narrative_length), narrative_length > 0)
      validate(need(nrow(df) > 0, "Sem valores válidos de extensão narrativa."))

      if (isTRUE(input$sem_outliers)) {
        p99 <- quantile(df$narrative_length, 0.99, na.rm = TRUE)
        df <- df |> filter(narrative_length <= p99)
      }

      cats_ord <- levels(dados_nde$category_grp)[levels(dados_nde$category_grp) %in% as.character(df$category_grp)]

      p <- plot_ly(
        data = df,
        x = ~category_grp, y = ~narrative_length,
        color = ~category_grp, colors = CORES_CATEGORIA,
        type = "violin",
        box = list(visible = TRUE, width = 0.22, fillcolor = "#FFFFFF", line = list(color = COR_TEXTO, width = 1.6)),
        meanline = list(visible = TRUE, color = COR_VERMELHO),
        points = "outliers",
        spanmode = "hard",
        hovertemplate = "<b>%{x}</b><br>Caracteres: %{y:,.0f}<extra></extra>"
      ) |>
        layout(
          showlegend = FALSE,
          xaxis = list(
            title = "",
            categoryorder = "array", categoryarray = as.list(cats_ord),
            tickangle = -12, automargin = TRUE, showline = TRUE, linecolor = COR_EIXO,
            tickfont = list(size = 11, color = COR_TEXTO)
          ),
          yaxis = list(
            title = list(
              text = ifelse(input$escala == "log", "<b>Caracteres (Escala Log10)</b>", "<b>Caracteres</b>"),
              font = list(size = 11.5, color = COR_TEXTO)
            ),
            type = ifelse(input$escala == "log", "log", "linear"),
            gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
          ),
          margin = list(l = 64, r = 14, t = 10, b = 44),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })

    output$plot_box_int <- renderPlotly({
      df <- d1() |> filter(!is.na(interval_anos))
      validate(need(nrow(df) > 0, "Sem registros com datas válidas no recorte."))

      if (isTRUE(input$sem_outliers)) {
        p99 <- quantile(df$interval_anos, 0.99, na.rm = TRUE)
        df <- df |> filter(interval_anos <= p99)
      }

      p <- plot_ly(
        data = df,
        x = ~gender_lbl, y = ~interval_anos,
        color = ~gender_lbl, colors = CORES_GENERO,
        type = "box",
        boxpoints = "outliers",
        boxmean = TRUE,
        line = list(width = 2),
        hovertemplate = "<b>%{x}</b><br>Tempo de espera: %{y:.1f} anos<extra></extra>"
      ) |>
        layout(
          showlegend = FALSE,
          xaxis = list(
            title = "",
            categoryorder = "array", categoryarray = list("Feminino", "Masculino"),
            showline = TRUE, linecolor = COR_EIXO, tickfont = list(size = 12, color = COR_TEXTO)
          ),
          yaxis = list(
            title = list(text = "<b>Tempo até o registro (anos)</b>", font = list(size = 11.5, color = COR_TEXTO)),
            gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
          ),
          margin = list(l = 60, r = 14, t = 10, b = 34),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })

    output$tabela <- renderDT({
      df <- d1()
      resumo_var <- function(x, nome) {
        x_v <- x[!is.na(x)]
        tibble(
          `Indicador` = nome,
          `Válidos (n)` = length(x_v),
          `Ausentes` = sum(is.na(x)),
          `Média` = ifelse(length(x_v) > 0, round(mean(x_v), 2), NA_real_),
          `Desvio Padrão` = ifelse(length(x_v) > 1, round(sd(x_v), 2), NA_real_),
          `Mínimo` = ifelse(length(x_v) > 0, round(min(x_v), 1), NA_real_),
          `Q1 (25%)` = ifelse(length(x_v) > 0, round(quantile(x_v, 0.25), 1), NA_real_),
          `Mediana` = ifelse(length(x_v) > 0, round(median(x_v), 1), NA_real_),
          `Q3 (75%)` = ifelse(length(x_v) > 0, round(quantile(x_v, 0.75), 1), NA_real_),
          `Máximo` = ifelse(length(x_v) > 0, round(max(x_v), 1), NA_real_)
        )
      }

      tab <- bind_rows(
        resumo_var(df$greyson_score, "Pontuação na Escala Greyson (0–32)"),
        resumo_var(df$narrative_length, "Extensão do Relato (caracteres)"),
        resumo_var(df$interval_anos, "Tempo até o Registro (anos)"),
        resumo_var(df$n_ai, "Fenômenos Identificados por Relato (0–8)")
      )
      dt_padrao(tab, page_len = 5, dom = "t")
    })
  })
}
