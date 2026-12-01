# ==============================================================================
# ALÉM DO LIMIAR: ANÁLISE ESTATÍSTICA DE EXPERIÊNCIAS DE QUASE-MORTE (NDERF)
# Arquivo Principal — Conexão no Servidor e Orquestração das 10 Abas
# ==============================================================================
# Requisitos de pacotes (CRAN — compatível com shinyapps.io):
# install.packages(c("shiny", "bslib", "dplyr", "tidyr", "stringr",
#                    "readr", "lubridate", "plotly", "scales", "DT"))
#
# Estrutura esperada na mesma pasta (junto com nde_experiences.csv):
#   app.R                  (este arquivo — UI global + servidor)
#   dados_preparacao.R     (limpeza, tradução, paleta e helpers)
#   aba01_visao_geral.R    ... aba10_clinico_base.R (módulos das 10 abas)
# ==============================================================================

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(stringr)
library(readr)
library(lubridate)
library(plotly)
library(scales)
library(DT)

# 1. Carregamento da base preparada e dos 10 módulos de abas
source("dados_preparacao.R", encoding = "UTF-8")
source("aba01_visao_geral.R", encoding = "UTF-8")
source("aba02_validacao.R", encoding = "UTF-8")
source("aba03_correlacoes.R", encoding = "UTF-8")
source("aba04_intensidade.R", encoding = "UTF-8")
source("aba05_genero.R", encoding = "UTF-8")
source("aba06_coocorrencia.R", encoding = "UTF-8")
source("aba07_fenomenos.R", encoding = "UTF-8")
source("aba08_geografia.R", encoding = "UTF-8")
source("aba09_linha_tempo.R", encoding = "UTF-8")
source("aba10_clinico_base.R", encoding = "UTF-8")

# 2. Interface Global (Barra de Navegação + Estilo de Alto Contraste)
ui <- page_navbar(
  title = tags$span(
    style = "font-weight: 800; letter-spacing: 0.3px; font-size: 0.96rem; white-space: nowrap;",
    "ALÉM DO LIMIAR • PAINEL DE EQMs"
  ),
  fillable = FALSE,
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    bg = "#F8FAFC",
    fg = "#0F172A",
    primary = "#0F2942"
  ),
  header = tags$head(
    tags$style(HTML("
      .navbar {
        background-color: #0F2942 !important;
        padding: 0.32rem 0.75rem !important;
        min-height: 50px;
        box-shadow: 0 2px 6px rgba(15, 41, 66, 0.22);
      }
      .navbar-brand {
        margin-right: 0.85rem !important;
        color: #FFFFFF !important;
      }
      .navbar-nav {
        flex-wrap: wrap !important;
        gap: 2px;
      }
      .navbar .nav-link {
        color: rgba(255,255,255,0.86) !important;
        font-size: 0.76rem !important;
        font-weight: 600;
        text-transform: uppercase;
        letter-spacing: 0.25px;
        padding: 0.30rem 0.50rem !important;
        white-space: nowrap;
        border-bottom: 3px solid transparent;
      }
      .navbar .nav-link:hover {
        color: #FFFFFF !important;
        background-color: rgba(255,255,255,0.10);
        border-radius: 4px 4px 0 0;
      }
      .navbar .nav-link.active {
        color: #FFFFFF !important;
        font-weight: 800;
        border-bottom: 3px solid #38BDF8;
      }
      .tab-pane > .bslib-sidebar-layout {
        min-height: calc(100vh - 56px);
      }
      .bslib-sidebar-layout > .main {
        padding: 12px 16px !important;
        background-color: #F8FAFC;
      }
      .bslib-sidebar-layout > .sidebar {
        background-color: #EFF4FA !important;
        border-right: 1px solid #CBD5E1;
      }
      .bslib-sidebar-layout > .sidebar > .sidebar-content {
        padding: 12px 14px !important;
        gap: 4px !important;
      }
      .tab-banner {
        background: #FFFFFF;
        border: 1px solid #CBD5E1;
        border-left: 5px solid #0284C7;
        border-radius: 6px;
        padding: 10px 14px;
        margin-bottom: 10px;
        display: flex;
        justify-content: space-between;
        align-items: center;
        flex-wrap: wrap;
        gap: 8px;
        box-shadow: 0 1px 2px rgba(15, 23, 42, 0.04);
      }
      .tab-banner-title {
        font-size: 1.04rem;
        font-weight: 800;
        color: #0F2942;
        margin: 0;
      }
      .tab-banner-sub {
        font-size: 0.84rem;
        color: #475569;
        margin: 2px 0 0 0;
      }
      .sidebar-section-title {
        font-size: 0.77rem;
        font-weight: 800;
        color: #0F2942;
        text-transform: uppercase;
        letter-spacing: 0.45px;
        margin-top: 7px;
        margin-bottom: 2px;
      }
      .sidebar .shiny-input-container {
        margin-bottom: 6px !important;
        font-size: 0.85rem;
        color: #0F172A;
      }
      .sidebar .form-check {
        margin-bottom: 2px;
        min-height: 1.2rem;
      }
      .sidebar .irs {
        height: 36px;
        margin-top: -4px;
      }
      .sidebar .selectize-input {
        max-height: 92px;
        overflow-y: auto;
        padding: 4px 6px !important;
        font-size: 0.82rem;
      }
      .sidebar-summary {
        background: #FFFFFF;
        border: 1px solid #CBD5E1;
        border-left: 4px solid #0284C7;
        border-radius: 6px;
        padding: 8px 10px;
        margin-top: 8px;
        font-size: 0.83rem;
        line-height: 1.48;
        color: #0F172A;
      }
      .sidebar-note {
        font-size: 0.76rem;
        color: #475569;
        margin-top: 5px;
        line-height: 1.35;
      }
      .card {
        background-color: #FFFFFF;
        border: 1px solid #CBD5E1;
        border-radius: 6px;
        box-shadow: 0 1px 3px rgba(15, 23, 42, 0.06);
        margin-bottom: 0 !important;
      }
      .card-header {
        background-color: #F1F5F9;
        border-bottom: 1px solid #CBD5E1;
        font-size: 0.83rem;
        font-weight: 800;
        text-transform: uppercase;
        letter-spacing: 0.3px;
        color: #0F2942;
        padding: 7px 12px;
      }
      .card-body {
        padding: 8px 10px !important;
      }
      .header-inline-ctrl {
        display: flex;
        justify-content: space-between;
        align-items: center;
        gap: 8px;
        flex-wrap: wrap;
      }
      .header-inline-ctrl .shiny-input-container {
        margin-bottom: 0 !important;
        width: auto !important;
        font-size: 0.78rem;
        text-transform: none;
        font-weight: 600;
        color: #0F172A;
      }
      .header-inline-ctrl .form-check-inline {
        margin-right: 8px;
        margin-bottom: 0;
        min-height: auto;
      }
      .card.bslib-full-screen .plotly.html-widget {
        height: 82vh !important;
      }
      table.dataTable {
        font-size: 0.84rem !important;
      }
      table.dataTable thead th {
        background-color: #EFF4FA !important;
        color: #0F2942 !important;
        font-weight: 800 !important;
      }
      .dataTables_wrapper .dataTables_filter input {
        border: 1px solid #CBD5E1;
        border-radius: 4px;
        padding: 2px 6px;
        font-size: 0.82rem;
      }
    "))
  ),

  # Abas modulares (1 a 10)
  aba01_ui("aba01"),
  aba02_ui("aba02"),
  aba03_ui("aba03"),
  aba04_ui("aba04"),
  aba05_ui("aba05"),
  aba06_ui("aba06"),
  aba07_ui("aba07"),
  aba08_ui("aba08"),
  aba09_ui("aba09"),
  aba10_ui("aba10")
)

# 3. Conexão dos Módulos no Servidor Shiny
server <- function(input, output, session) {
  aba01_server("aba01")
  aba02_server("aba02")
  aba03_server("aba03")
  aba04_server("aba04")
  aba05_server("aba05")
  aba06_server("aba06")
  aba07_server("aba07")
  aba08_server("aba08")
  aba09_server("aba09")
  aba10_server("aba10")
}

# 4. Inicialização do Aplicativo
shinyApp(ui = ui, server = server)
