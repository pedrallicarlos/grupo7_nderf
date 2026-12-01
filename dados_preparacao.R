# ==============================================================================
# 0. LIMPEZA, PREPARAÇÃO DOS DADOS, PALETA E FUNÇÕES AUXILIARES
# ==============================================================================

library(dplyr)
library(tidyr)
library(stringr)
library(readr)
library(lubridate)
library(plotly)
library(scales)
library(DT)

# ------------------------------------------------------------------------------
# 1. PALETA DE ALTO CONTRASTE E RÓTULOS EM PORTUGUÊS
# ------------------------------------------------------------------------------

COR_PRIMARIA       <- "#0F2942"
COR_BARRA          <- "#0284C7"
COR_BARRA_DESTAQUE <- "#1D4ED8"
COR_BARRA_SUAVE    <- "#38BDF8"
COR_VERDE          <- "#059669"
COR_VERMELHO       <- "#DC2626"
COR_AMBAR          <- "#D97706"
COR_ROXO           <- "#7C3AED"
COR_CINZA          <- "#475569"
COR_TEXTO          <- "#0F172A"
COR_EIXO           <- "#1E293B"
COR_GRADE          <- "#E2E8F0"

CORES_GENERO <- c(
  "Feminino"  = "#E11D48",
  "Masculino" = "#0284C7"
)

CORES_CATEGORIA <- c(
  "EQM Confirmada" = "#1D4ED8",
  "EQM Provável"   = "#059669",
  "EQM Possível"   = "#D97706",
  "Similar à EQM"  = "#7C3AED",
  "Outras"         = "#475569"
)

CORES_CLINICA <- c(
  "Com Morte Clínica" = "#1D4ED8",
  "Sem Morte Clínica" = "#DC2626"
)

AI_COLS <- c(
  "ai_clinical", "ai_obe", "ai_unity", "ai_esp",
  "ai_hellish", "ai_world_future", "ai_past_lives", "ai_aliens"
)

AI_LABELS <- c(
  ai_clinical     = "Morte Clínica",
  ai_obe          = "Experiência Fora do Corpo",
  ai_unity        = "Sensação de Unidade",
  ai_esp          = "Percepção Extrassensorial",
  ai_hellish      = "Vivência Aflitiva / Sombria",
  ai_world_future = "Visões do Futuro",
  ai_past_lives   = "Memórias de Vidas Passadas",
  ai_aliens       = "Encontros Extraterrestres"
)

AI_LABELS_CURTO <- c(
  ai_clinical     = "Morte Clínica",
  ai_obe          = "Fora do Corpo",
  ai_unity        = "Unidade",
  ai_esp          = "Extrassensorial",
  ai_hellish      = "Aflitiva",
  ai_world_future = "Visão de Futuro",
  ai_past_lives   = "Vidas Passadas",
  ai_aliens       = "Extraterrestres"
)

ALTURA_G1 <- "370px"
ALTURA_G2 <- "400px"

# ------------------------------------------------------------------------------
# 2. FUNÇÕES AUXILIARES DE FORMATAÇÃO, GRÁFICOS E TABELAS
# ------------------------------------------------------------------------------

fmt_int <- function(x) {
  ifelse(is.na(x), "—", number(x, accuracy = 1, big.mark = ".", decimal.mark = ","))
}

fmt_dec <- function(x, acc = 0.1) {
  ifelse(is.na(x), "—", number(x, accuracy = acc, big.mark = ".", decimal.mark = ","))
}

fmt_pct <- function(x, acc = 0.1) {
  ifelse(is.na(x), "—", paste0(number(x, accuracy = acc, big.mark = ".", decimal.mark = ","), "%"))
}

fmt_pval <- function(p) {
  ifelse(is.na(p), "—", ifelse(p < 0.001, "< 0,001", sprintf("%.4f", p)))
}

plotly_limpo <- function(p) {
  p |> config(displayModeBar = FALSE, locale = "pt-BR")
}

calc_cor <- function(x, y, metodo) {
  ok <- !is.na(x) & !is.na(y)
  n <- sum(ok)
  if (n < 3 || sd(x[ok]) == 0 || sd(y[ok]) == 0) {
    return(list(n = n, est = NA_real_, p = NA_real_))
  }
  ct <- suppressWarnings(cor.test(x[ok], y[ok], method = metodo))
  list(n = n, est = unname(ct$estimate), p = ct$p.value)
}

dt_padrao <- function(df, page_len = 8, dom = "tip", scroll_x = TRUE) {
  datatable(
    df,
    rownames = FALSE,
    class = "compact stripe hover row-border",
    options = list(
      pageLength = page_len,
      dom = dom,
      scrollX = scroll_x,
      language = list(
        search = "Buscar:",
        lengthMenu = "Mostrar _MENU_ registros",
        info = "Mostrando _START_ a _END_ de _TOTAL_ registros",
        infoEmpty = "Nenhum registro disponível",
        infoFiltered = "(filtrado de _MAX_ registros)",
        zeroRecords = "Nenhum resultado encontrado",
        paginate = list(
          previous = "Anterior",
          `next` = "Próxima"
        )
      )
    )
  )
}

# ------------------------------------------------------------------------------
# 3. FUNÇÕES DE PADRONIZAÇÃO E TRADUÇÃO
# ------------------------------------------------------------------------------

padronizar_idioma <- function(x) {
  x_low <- tolower(trimws(as.character(x)))
  case_when(
    x_low %in% c("english", "en")                  ~ "Inglês",
    x_low %in% c("fr", "french", "français")       ~ "Francês",
    x_low %in% c("es", "español", "spanish")       ~ "Espanhol",
    x_low %in% c("ar", "arabic")                   ~ "Árabe",
    x_low %in% c("nl", "nederlands", "dutch")      ~ "Holandês",
    x_low %in% c("sv", "swedish")                  ~ "Sueco",
    x_low %in% c("german", "de", "deutsch")        ~ "Alemão",
    x_low %in% c("portuguese", "pt", "português")  ~ "Português",
    x_low %in% c("id", "indonesian")               ~ "Indonésio",
    x_low %in% c("it", "italian", "italiano")      ~ "Italiano",
    x_low %in% c("pl", "polish")                   ~ "Polonês",
    x_low %in% c("ru", "russian")                  ~ "Russo",
    is.na(x_low) | x_low == ""                     ~ "Não informado",
    TRUE                                           ~ str_to_title(x_low)
  )
}

padronizar_pais_geo <- function(x) {
  x_clean <- trimws(as.character(x))
  x_low   <- tolower(x_clean)
  case_when(
    is.na(x_clean) | x_low %in% c("", "unknown", "not specified", "u", "hospital") ~ "Não informado",
    x_low %in% c("united states", "usa", "us", "tennessee", "kentucky", "ohio",
                 "iowa", "oregon", "bridgeport", "american samoa")                  ~ "United States",
    x_low %in% c("united kingdom", "uk", "england", "britain", "wales", "scotland") ~ "United Kingdom",
    x_low %in% c("canada", "nova scotia")                                           ~ "Canada",
    x_low %in% c("switzerland", "geneva")                                           ~ "Switzerland",
    x_low %in% c("israel", "jerusalem")                                             ~ "Israel",
    x_low %in% c("poland", "polska")                                                ~ "Poland",
    x_low %in% c("netherlands", "nederland", "holland")                             ~ "Netherlands",
    x_low %in% c("trinidad", "trinidad and tobago")                                 ~ "Trinidad and Tobago",
    x_low %in% c("soviet union", "russia")                                          ~ "Russia",
    TRUE                                                                            ~ x_clean
  )
}

traduzir_pais_pt <- function(x_geo) {
  mapa <- c(
    "United States"        = "Estados Unidos",
    "United Kingdom"       = "Reino Unido",
    "Canada"               = "Canadá",
    "Australia"            = "Austrália",
    "Germany"              = "Alemanha",
    "France"               = "França",
    "Brazil"               = "Brasil",
    "Netherlands"          = "Países Baixos",
    "Switzerland"          = "Suíça",
    "Sweden"               = "Suécia",
    "Spain"                = "Espanha",
    "Italy"                = "Itália",
    "Poland"               = "Polônia",
    "Russia"               = "Rússia",
    "India"                = "Índia",
    "South Africa"         = "África do Sul",
    "New Zealand"          = "Nova Zelândia",
    "Mexico"               = "México",
    "Ireland"              = "Irlanda",
    "Belgium"              = "Bélgica",
    "Austria"              = "Áustria",
    "Norway"               = "Noruega",
    "Denmark"              = "Dinamarca",
    "Finland"              = "Finlândia",
    "Japan"                = "Japão",
    "South Korea"          = "Coreia do Sul",
    "Turkey"               = "Turquia",
    "Greece"               = "Grécia",
    "Egypt"                = "Egito",
    "Saudi Arabia"         = "Arábia Saudita",
    "United Arab Emirates" = "Emirados Árabes Unidos",
    "Indonesia"            = "Indonésia",
    "Philippines"          = "Filipinas",
    "Malaysia"             = "Malásia",
    "Singapore"            = "Singapura",
    "Thailand"             = "Tailândia",
    "Vietnam"              = "Vietnã",
    "Colombia"             = "Colômbia",
    "Ecuador"              = "Equador",
    "Bolivia"              = "Bolívia",
    "Uruguay"              = "Uruguai",
    "Paraguay"             = "Paraguai",
    "Panama"               = "Panamá",
    "Puerto Rico"          = "Porto Rico",
    "Dominican Republic"   = "República Dominicana",
    "Trinidad and Tobago"  = "Trinidad e Tobago",
    "Czech Republic"       = "República Tcheca",
    "Czechia"              = "República Tcheca",
    "Hungary"              = "Hungria",
    "Romania"              = "Romênia",
    "Ukraine"              = "Ucrânia",
    "Croatia"              = "Croácia",
    "Serbia"               = "Sérvia",
    "Bulgaria"             = "Bulgária",
    "Slovakia"             = "Eslováquia",
    "Slovenia"             = "Eslovênia",
    "Estonia"              = "Estônia",
    "Latvia"               = "Letônia",
    "Lithuania"            = "Lituânia",
    "Iceland"              = "Islândia",
    "Morocco"              = "Marrocos",
    "Nigeria"              = "Nigéria",
    "Kenya"                = "Quênia",
    "Algeria"              = "Argélia",
    "Tunisia"              = "Tunísia",
    "Jordan"               = "Jordânia",
    "Lebanon"              = "Líbano",
    "Syria"                = "Síria",
    "Iraq"                 = "Iraque",
    "Iran"                 = "Irã",
    "Pakistan"             = "Paquistão",
    "Bangladesh"           = "Bangladesh",
    "Não informado"        = "Não informado"
  )
  out <- unname(mapa[x_geo])
  ifelse(is.na(out), x_geo, out)
}

traduzir_rotulo_nde <- function(x) {
  x_clean <- ifelse(is.na(x) | trimws(as.character(x)) == "", "Não informada", trimws(as.character(x)))
  x_low   <- tolower(x_clean)
  case_when(
    x_low %in% c("nde", "ndes")                                           ~ "EQM Confirmada",
    x_low %in% c("probable nde", "probable ndes")                         ~ "EQM Provável",
    x_low %in% c("possible nde", "possible ndes")                         ~ "EQM Possível",
    x_low %in% c("nde-like", "nde like", "nde-like experience")           ~ "Similar à EQM",
    x_low %in% c("sde", "shared death experience")                        ~ "Morte Compartilhada",
    x_low %in% c("obe", "out of body experience", "out-of-body")          ~ "Fora do Corpo",
    x_low %in% c("ste", "spiritually transformative experience")          ~ "Experiência Espiritual",
    x_low %in% c("adc", "after death communication")                      ~ "Comunicação Pós-Morte",
    x_low %in% c("pre-birth experience", "prebirth", "pbe")               ~ "Experiência Pré-Nascimento",
    x_low %in% c("prayer", "prayer experience")                           ~ "Experiência de Oração",
    x_low %in% c("dream", "dreams", "nde-like dream")                     ~ "Sonho / Vivência Onírica",
    x_low %in% c("vision", "visions", "deathbed vision")                  ~ "Visão",
    x_low %in% c("fear-death", "fear-death experience", "fde")            ~ "Medo da Morte",
    x_low %in% c("drug/alcohol", "drug", "substance")                     ~ "Uso de Substâncias",
    x_low %in% c("other", "other experience", "others")                   ~ "Outras",
    x_low %in% c("uncertain", "unknown", "unclassified")                  ~ "Incerta",
    x_low %in% c("not nde", "non-nde")                                    ~ "Não é EQM",
    x_low == "não informada"                                              ~ "Não informada",
    TRUE                                                                  ~ x_clean
  )
}

parse_data_segura <- function(x) {
  if (inherits(x, "POSIXt")) {
    return(as.Date(x, tz = "UTC"))
  }
  if (inherits(x, "Date")) {
    return(x)
  }
  x_chr <- trimws(as.character(x))
  x_chr[x_chr == "" | tolower(x_chr) == "na"] <- NA_character_
  as.Date(substr(x_chr, 1, 10), format = "%Y-%m-%d")
}

# ------------------------------------------------------------------------------
# 4. CARREGAMENTO E PREPARAÇÃO FINAL DA BASE
# ------------------------------------------------------------------------------

carregar_dados_nde <- function(caminho = "nde_experiences.csv") {
  df <- read_csv(caminho, show_col_types = FALSE) |>
    mutate(
      gender_lbl = factor(
        case_when(
          gender == "F" ~ "Feminino",
          gender == "M" ~ "Masculino",
          TRUE          ~ "Não informado"
        ),
        levels = c("Feminino", "Masculino")
      ),
      category_pt = traduzir_rotulo_nde(category),
      category_grp = factor(
        case_when(
          category_pt == "EQM Confirmada" ~ "EQM Confirmada",
          category_pt == "EQM Provável"   ~ "EQM Provável",
          category_pt == "EQM Possível"   ~ "EQM Possível",
          category_pt == "Similar à EQM"  ~ "Similar à EQM",
          TRUE                            ~ "Outras"
        ),
        levels = c("EQM Confirmada", "EQM Provável", "EQM Possível", "Similar à EQM", "Outras")
      ),
      classification_pt = traduzir_rotulo_nde(classification),
      language_pt = padronizar_idioma(language),
      country_geo = padronizar_pais_geo(country),
      country_pt  = traduzir_pais_pt(country_geo),
      post_dt = parse_data_segura(post_date),
      exp_dt  = parse_data_segura(exp_date),
      post_year = as.integer(format(post_dt, "%Y")),
      exp_year  = as.integer(format(exp_dt, "%Y")),
      exp_decade = ifelse(!is.na(exp_year), paste0("Anos ", floor(exp_year / 10) * 10), NA_character_),
      interval_raw_anos = as.numeric(difftime(post_dt, exp_dt, units = "days")) / 365.25,
      interval_anos = ifelse(!is.na(interval_raw_anos) & interval_raw_anos >= 0, interval_raw_anos, NA_real_),
      is_valid_nde = !is.na(greyson_score) & greyson_score >= 7,
      clinical_lbl = factor(
        ifelse(ai_clinical, "Com Morte Clínica", "Sem Morte Clínica"),
        levels = c("Com Morte Clínica", "Sem Morte Clínica")
      ),
      n_ai = as.integer(ai_obe) + as.integer(ai_unity) + as.integer(ai_hellish) +
             as.integer(ai_clinical) + as.integer(ai_esp) + as.integer(ai_past_lives) +
             as.integer(ai_world_future) + as.integer(ai_aliens),
      n_ai_sem_clinica = n_ai - as.integer(ai_clinical),
      ai_resumo = ""
    )

  mat_ai <- as.matrix(df[, AI_COLS, drop = FALSE])
  df$ai_resumo <- apply(mat_ai, 1, function(v) {
    ativos <- AI_LABELS_CURTO[AI_COLS[as.logical(v)]]
    if (length(ativos) == 0) "Nenhum" else paste(ativos, collapse = ", ")
  })

  df
}

dados_nde <- carregar_dados_nde()

dados_ai_long <- dados_nde |>
  select(
    entry_id, gender_lbl, category_grp, category_pt, classification_pt,
    country_geo, country_pt, language_pt, greyson_score, is_valid_nde,
    narrative_length, interval_anos, exp_year, exp_decade, clinical_lbl,
    n_ai, all_of(AI_COLS)
  ) |>
  pivot_longer(
    cols = all_of(AI_COLS),
    names_to = "ai_var",
    values_to = "presente"
  ) |>
  mutate(
    ai_lbl = factor(AI_LABELS[ai_var], levels = rev(unname(AI_LABELS))),
    ai_curto = AI_LABELS_CURTO[ai_var]
  )

IDIOMAS_DISPONIVEIS <- dados_nde |> count(language_pt, sort = TRUE) |> pull(language_pt)
PAISES_DISPONIVEIS  <- dados_nde |> count(country_pt, sort = TRUE) |> pull(country_pt)
CLASSES_DISPONIVEIS <- dados_nde |> count(classification_pt, sort = TRUE) |> pull(classification_pt)
