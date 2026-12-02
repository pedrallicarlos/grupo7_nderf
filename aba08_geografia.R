# ==============================================================================
# ABA 8: DISTRIBUIÇÃO GEOGRÁFICA E PAÍSES
# ==============================================================================

aba08_ui <- function(id) {
  ns <- NS(id)

  nav_panel(
    title = "8. Geografia",
    layout_sidebar(
      sidebar = sidebar(
        width = 264, open = "always",
        div(class = "sidebar-section-title", style = "margin-top:0;", "Configuração Geográfica"),
        selectInput(
          ns("metrica"), "Indicador do Mapa e Ranking",
          choices = c(
            "Total de Relatos (n)" = "n",
            "Taxa de EQM Confirmada (%)" = "pct_nde",
            "Pontuação Greyson Média" = "mean_greyson",
            "Taxa de Validação Greyson ≥ 7 (%)" = "pct_val",
            "Extensão Mediana do Relato" = "med_len"
          ),
          selected = "n"
        ),
        sliderInput(
          ns("top_n"), "Quantidade de países no ranking",
          min = 5, max = 20, value = 12, step = 1, ticks = FALSE
        ),
        sliderInput(
          ns("min_n"), "Mínimo de relatos por país",
          min = 1, max = 10, value = 1, step = 1, ticks = FALSE
        ),
        checkboxInput(
          ns("excluir_eua"),
          "Ocultar Estados Unidos (destacar demais)",
          value = FALSE
        ),
        checkboxInput(
          ns("excluir_ni"),
          "Ocultar registros sem país informado",
          value = TRUE
        ),
        uiOutput(ns("resumo"))
      ),

      div(
        class = "tab-banner",
        div(
          p(class = "tab-banner-title", "Distribuição Geográfica e Indicadores por País"),
          p(class = "tab-banner-sub", "Mapeamento mundial dos relatos após padronização territorial e comparação de indicadores entre países.")
        )
      ),

      layout_columns(
        col_widths = c(7, 5), class = "mb-2", gap = "10px",
        card(
          full_screen = TRUE,
          card_header("Distribuição Mundial dos Relatos"),
          card_body(plotlyOutput(ns("plot_mapa"), height = ALTURA_G2))
        ),
        card(
          full_screen = TRUE,
          card_header("Países em Destaque no Indicador Selecionado"),
          card_body(plotlyOutput(ns("plot_ranking"), height = ALTURA_G2))
        )
      ),

      card(
        card_header("Indicadores Consolidados por País"),
        card_body(DTOutput(ns("tabela")))
      )
    )
  )
}

aba08_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    d8_paises <- reactive({
      df <- dados_nde
      if (isTRUE(input$excluir_ni)) {
        df <- df |> filter(country_pt != "Não informado")
      }
      if (isTRUE(input$excluir_eua)) {
        df <- df |> filter(country_geo != "United States")
      }

      ai_top <- dados_ai_long |>
        filter(entry_id %in% df$entry_id, presente) |>
        count(country_pt, ai_curto, name = "n_ai_c") |>
        group_by(country_pt) |>
        slice_max(n_ai_c, n = 1, with_ties = FALSE) |>
        ungroup() |>
        select(country_pt, top_ai = ai_curto)

      res <- df |>
        group_by(country_geo, country_pt) |>
        summarise(
          n = n(),
          n_nde = sum(category_grp == "EQM Confirmada"),
          pct_nde = 100 * mean(category_grp == "EQM Confirmada"),
          mean_greyson = mean(greyson_score, na.rm = TRUE),
          med_greyson  = median(greyson_score, na.rm = TRUE),
          pct_val = 100 * mean(is_valid_nde, na.rm = TRUE),
          med_len = median(narrative_length, na.rm = TRUE),
          .groups = "drop"
        ) |>
        left_join(ai_top, by = "country_pt") |>
        mutate(top_ai = replace_na(top_ai, "—")) |>
        filter(n >= input$min_n)

      validate(need(nrow(res) > 0, "Nenhum país atende ao mínimo de relatos selecionado."))
      res
    })

    output$resumo <- renderUI({
      res <- d8_paises()
      tot <- sum(res$n)
      lider <- res |> arrange(desc(n)) |> slice_head(n = 1)
      div(
        class = "sidebar-summary",
        tags$div(style = "font-weight:800; color:#0F2942; margin-bottom:3px;", "PANORAMA GEOGRÁFICO"),
        tags$div("Países exibidos: ", tags$strong(fmt_int(nrow(res)))),
        tags$div("Relatos cobertos: ", tags$strong(fmt_int(tot))),
        tags$div("Maior volume: ", tags$strong(sprintf("%s (%d | %.1f%%)", lider$country_pt, lider$n, 100 * lider$n / max(1, tot)))),
        div(class = "sidebar-note", "Registros de estados e cidades (ex.: Ohio, Inglaterra, Nova Escócia) foram padronizados para seus países soberanos.")
      )
    })

    output$plot_mapa <- renderPlotly({
      res <- d8_paises() |> filter(country_geo != "Não informado")
      validate(need(nrow(res) > 0, "Sem países mapeáveis no recorte."))

      met <- input$metrica
      res$valor <- res[[met]]
      tit_bar <- switch(
        met,
        n = "Relatos",
        pct_nde = "% EQM",
        mean_greyson = "Greyson",
        pct_val = "% ≥ 7",
        med_len = "Caracteres"
      )

      p <- plot_geo(res) |>
        add_trace(
          z = ~valor,
          locations = ~country_geo,
          locationmode = "country names",
          color = ~valor,
          colorscale = list(c(0, "#E0F2FE"), c(0.30, "#38BDF8"), c(0.65, "#0284C7"), c(1, "#0F2942")),
          marker = list(line = list(color = "#FFFFFF", width = 0.7)),
          colorbar = list(title = tit_bar, thickness = 13, len = 0.78),
          text = ~paste0(
            "<b>", country_pt, "</b><br>",
            "Relatos: <b>", n, "</b> (EQM Conf.: ", sprintf("%.1f%%", pct_nde), ")<br>",
            "Greyson médio: <b>", sprintf("%.2f", mean_greyson), "</b> | ≥ 7: ", sprintf("%.1f%%", pct_val), "<br>",
            "Mediana relato: ", fmt_int(med_len), " car.<br>",
            "Fenômeno principal: ", top_ai
          ),
          hoverinfo = "text"
        ) |>
        layout(
          geo = list(
            showframe = FALSE,
            showcoastlines = TRUE,
            coastlinecolor = "#64748B",
            showland = TRUE,
            landcolor = "#E2E8F0",
            showocean = TRUE,
            oceancolor = "#F8FAFC",
            projection = list(type = "natural earth")
          ),
          margin = list(l = 0, r = 0, t = 6, b = 0),
          paper_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })

    output$plot_ranking <- renderPlotly({
      res <- d8_paises()
      met <- input$metrica
      res$valor <- res[[met]]

      top_p <- res |>
        arrange(desc(valor), desc(n)) |>
        slice_head(n = input$top_n) |>
        arrange(valor)

      lbl_txt <- switch(
        met,
        n = sprintf(" <b>%d</b>", top_p$n),
        pct_nde = sprintf(" <b>%.1f%%</b> (n=%d)", top_p$pct_nde, top_p$n),
        mean_greyson = sprintf(" <b>%.2f</b> (n=%d)", top_p$mean_greyson, top_p$n),
        pct_val = sprintf(" <b>%.1f%%</b> (n=%d)", top_p$pct_val, top_p$n),
        med_len = paste0(" <b>", fmt_int(top_p$med_len), "</b>")
      )

      p <- plot_ly(
        data = top_p,
        x = ~valor, y = ~country_pt,
        type = "bar", orientation = "h",
        marker = list(
          color = ifelse(top_p$valor == max(top_p$valor, na.rm = TRUE), COR_BARRA_DESTAQUE, COR_BARRA),
          line = list(color = COR_PRIMARIA, width = 0.7)
        ),
        text = lbl_txt,
        textposition = "outside", cliponaxis = FALSE,
        textfont = list(size = 10.8, color = COR_TEXTO),
        customdata = ~paste0(
          "<b>", country_pt, "</b><br>",
          "Relatos: ", n, " | % EQM Conf.: ", sprintf("%.1f%%", pct_nde), "<br>",
          "Greyson médio: ", sprintf("%.2f", mean_greyson), " | % ≥ 7: ", sprintf("%.1f%%", pct_val)
        ),
        hovertemplate = "%{customdata}<extra></extra>"
      ) |>
        layout(
          showlegend = FALSE,
          bargap = 0.22,
          xaxis = list(
            title = list(text = "<b>Indicador selecionado</b>", font = list(size = 11.5, color = COR_TEXTO)),
            range = c(0, max(top_p$valor, 1, na.rm = TRUE) * 1.34),
            gridcolor = COR_GRADE, showline = TRUE, linecolor = COR_EIXO, zeroline = FALSE
          ),
          yaxis = list(
            title = "", categoryorder = "array", categoryarray = as.list(top_p$country_pt),
            automargin = TRUE, showgrid = FALSE, showline = TRUE, linecolor = COR_EIXO,
            tickfont = list(size = 11, color = COR_TEXTO)
          ),
          margin = list(l = 10, r = 72, t = 10, b = 42),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
        )
      plotly_limpo(p)
    })

    output$tabela <- renderDT({
      tab <- d8_paises() |>
        arrange(desc(n)) |>
        transmute(
          `País` = country_pt,
          `Relatos (n)` = n,
          `EQM Conf. (n)` = n_nde,
          `% EQM Conf.` = round(pct_nde, 1),
          `Greyson Médio` = round(mean_greyson, 2),
          `Greyson Mediano` = round(med_greyson, 1),
          `% Greyson ≥ 7` = round(pct_val, 1),
          `Mediana Caracteres` = round(med_len, 0),
          `Fenômeno Principal` = top_ai
        )
      dt_padrao(tab, page_len = 8)
    })
  })
}
