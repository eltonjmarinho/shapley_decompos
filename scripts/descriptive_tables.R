#' Gerador de tabelas descritivas em LaTeX
#'
#' Cria tabelas de frequências válidas (percentuais) para variáveis categóricas
#' e estatísticas resumo para variáveis numéricas, tanto para a base completa
#' (`data`) quanto para a base filtrada (`data_teste`) e para subamostras
#' regionais por macrorregião.

library(tidyverse)
library(knitr)
library(kableExtra)

source("models/data_preparation.R")

macro_from_uf <- function(uf) {
  if (is.na(uf)) return(NA_character_)
  if (uf %in% c(11, 12, 13, 14, 15, 16, 17)) return("Norte")
  if (uf %in% c(21, 22, 23, 24, 25, 26, 27, 28, 29)) return("Nordeste")
  if (uf %in% c(31, 32, 33, 35)) return("Sudeste")
  if (uf %in% c(41, 42, 43)) return("Sul")
  if (uf %in% c(50, 51, 52, 53)) return("Centro-Oeste")
  return(NA_character_)
}

clean_income <- function(x, upper = 99999999) {
  x_num <- as.numeric(x)
  x_num[x_num > upper] <- NA_real_  # remove códigos de não resposta/extremos
  x_num
}

wrap_resize <- function(tex, width = "0.9\\\\textwidth") {
  # Wrap only the tabular environment (not the float) to avoid floats inside boxes.
  start_pat <- "\\\\begin\\{tabular\\}(\\[[^]]*\\])?(\\{[^}]*\\})"
  if (grepl(start_pat, tex, perl = TRUE)) {
    tex <- sub(
      start_pat,
      paste0("\\\\resizebox{", width, "}{!}{%\n\\\\begin{tabular}\\1\\2"),
      tex,
      perl = TRUE
    )
    tex <- sub("\\\\end\\{tabular\\}", "\\\\end{tabular}\n}", tex)
  }
  tex
}

unnumber_caption <- function(tex) {
  gsub("\\\\caption\\{", "\\\\caption*{", tex)
}

add_labels <- function(df) {
  df %>%
    mutate(
      condicao_atividade = factor(as.numeric(V4704), levels = c(1, 2),
                                  labels = c("Economicamente ativas", "Não economicamente ativas")),
      condicao_ocupacao = factor(as.numeric(V4805), levels = c(1, 2),
                                 labels = c("Ocupadas", "Desocupadas")),
      posicao_ocupacao = factor(as.numeric(V4706),
                                levels = c(1, 2, 3, 4, 6, 7, 9, 10, 11, 12, 13),
                                labels = c("Empregado com carteira", "Militar", "Funcionário público estatutário",
                                           "Empregado sem carteira", "Doméstico com carteira", "Doméstico sem carteira",
                                           "Conta própria", "Empregador", "Produção próprio consumo",
                                           "Construção próprio uso", "Não remunerado")),
      grupamento_atividade = factor(as.numeric(V4809), levels = 1:13,
                                    labels = c("Agrícola", "Outras atividades industriais", "Indústria de transformação",
                                               "Construção", "Comércio e reparação", "Alojamento e alimentação",
                                               "Transporte, armazenagem e comunicação", "Administração pública",
                                               "Educação, saúde e serviços sociais", "Serviços domésticos",
                                               "Outros serviços coletivos", "Outras atividades", "Atividades maldefinidas")),
      educacao = factor(as.numeric(V4745), levels = 1:8,
                        labels = c("Sem instrução", "Fundamental incompleto", "Fundamental completo",
                                   "Médio incompleto", "Médio completo", "Superior incompleto",
                                   "Superior completo", "Não determinado")),
      ocupacao_categoria = factor(as.numeric(V4810), levels = 1:10,
                                  labels = c("Dirigentes em geral", "Profissionais das ciências e artes",
                                             "Técnicos de nível médio", "Trabalhadores de serviços administrativos",
                                             "Trabalhadores dos serviços", "Vendedores e prestadores de serviço",
                                             "Trabalhadores agrícolas", "Trabalhadores da produção",
                                             "Membros das forças armadas", "Ocupações maldefinidas")),
      previdencia = factor(as.numeric(V4711), levels = c(1, 2),
                           labels = c("Contribuinte", "Não contribuinte")),
      rendimento_trabalho = clean_income(V4718),
      rendimento_pc = clean_income(V4750),
      UF_num = as.numeric(UF),
      macro_region = vapply(UF_num, macro_from_uf, character(1))
    )
}

fmt_two <- function(x) formatC(x, format = "f", digits = 2)

footnote_text <- "Fonte: Elaboração própria com base em dados da PNAD"

cat_vars <- c(
  "condicao_atividade", "condicao_ocupacao", "posicao_ocupacao",
  "grupamento_atividade", "ocupacao_categoria", "previdencia", "educacao"
)

cat_var_levels <- c(
  "condicao_atividade",
  "condicao_ocupacao",
  "posicao_ocupacao",
  "grupamento_atividade",
  "ocupacao_categoria",
  "previdencia",
  "educacao"
)

cat_var_labels <- c(
  "V4704",
  "V4805",
  "V4706",
  "V4809",
  "V4810",
  "V4711",
  "V4745"
)

label_categorical_vars <- function(df) {
  df %>%
    mutate(variable = factor(variable, levels = cat_var_levels, labels = cat_var_labels))
}

numeric_vars <- tibble(
  var = c("rendimento_trabalho", "rendimento_pc"),
  label = c(
    "V4718",
    "V4750"
  )
)

compute_pct <- function(df, var, region_var = NULL) {
  if (is.null(region_var)) {
    df %>%
      filter(!is.na(.data[[var]])) %>%
      count(level = .data[[var]], name = "n") %>%
      mutate(
        variable = var,
        percent = 100 * n / sum(n)
      ) %>%
      select(variable, level, percent)
  } else {
    df %>%
      filter(!is.na(.data[[var]]), !is.na(.data[[region_var]])) %>%
      group_by(.data[[region_var]]) %>%
      count(level = .data[[var]], name = "n") %>%
      mutate(
        variable = var,
        region = .data[[region_var]],
        percent = 100 * n / sum(n)
      ) %>%
      ungroup() %>%
      select(region, variable, level, percent)
  }
}

summarize_numeric_overall <- function(df, var, label) {
  x <- as.numeric(df[[var]])
  tibble(
    Variavel = label,
    N = sum(!is.na(x)),
    Media = mean(x, na.rm = TRUE),
    Mediana = median(x, na.rm = TRUE),
    Desvio = sd(x, na.rm = TRUE),
    P25 = quantile(x, 0.25, na.rm = TRUE),
    P75 = quantile(x, 0.75, na.rm = TRUE),
    Min = min(x, na.rm = TRUE),
    Max = max(x, na.rm = TRUE)
  ) %>%
    mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
    mutate(across(c(Media, Mediana, Desvio, P25, P75, Min, Max), fmt_two)) %>%
    mutate(N = as.integer(N))
}

summarize_numeric_regional <- function(df, var, label, region_var = "macro_region") {
  df %>%
    filter(!is.na(.data[[region_var]])) %>%
    mutate(valor = as.numeric(.data[[var]])) %>%
    group_by(.data[[region_var]]) %>%
    summarise(
      Variavel = label,
      N = sum(!is.na(valor)),
      Media = mean(valor, na.rm = TRUE),
      Mediana = median(valor, na.rm = TRUE),
      Desvio = sd(valor, na.rm = TRUE),
      P25 = quantile(valor, 0.25, na.rm = TRUE),
      P75 = quantile(valor, 0.75, na.rm = TRUE),
      Min = min(valor, na.rm = TRUE),
      Max = max(valor, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
    mutate(across(c(Media, Mediana, Desvio, P25, P75, Min, Max), fmt_two)) %>%
    mutate(N = as.integer(N)) %>%
    rename(Regiao = .data[[region_var]]) %>%
    select(Variavel, Regiao, everything())
}

if (!dir.exists("outputs")) dir.create("outputs", recursive = TRUE)

raw_data <- load_data("data/PNAD2014.RDS")
data <- prepare_exante_data(raw_data)
data <- add_labels(data)

data_teste <- create_test_dataset(data)
data_teste <- add_labels(data_teste)

overall_cat_data <- map_dfr(cat_vars, ~ compute_pct(data, .x)) %>%
  label_categorical_vars() %>%
  mutate(percent = fmt_two(round(percent, 2)))

overall_cat_teste <- map_dfr(cat_vars, ~ compute_pct(data_teste, .x)) %>%
  label_categorical_vars() %>%
  mutate(percent = fmt_two(round(percent, 2)))

regional_cat_data <- map_dfr(cat_vars, ~ compute_pct(data, .x, region_var = "macro_region")) %>%
  label_categorical_vars() %>%
  mutate(percent = round(percent, 2)) %>%
  pivot_wider(names_from = region, values_from = percent) %>%
  mutate(across(where(is.numeric), fmt_two)) %>%
  arrange(variable, level)

regional_cat_teste <- map_dfr(cat_vars, ~ compute_pct(data_teste, .x, region_var = "macro_region")) %>%
  label_categorical_vars() %>%
  mutate(percent = round(percent, 2)) %>%
  pivot_wider(names_from = region, values_from = percent) %>%
  mutate(across(where(is.numeric), fmt_two)) %>%
  arrange(variable, level)

overall_num_data <- map2_dfr(numeric_vars$var, numeric_vars$label, ~ summarize_numeric_overall(data, .x, .y))
overall_num_teste <- map2_dfr(numeric_vars$var, numeric_vars$label, ~ summarize_numeric_overall(data_teste, .x, .y))

regional_num_data <- map2_dfr(numeric_vars$var, numeric_vars$label, ~ summarize_numeric_regional(data, .x, .y))
regional_num_teste <- map2_dfr(numeric_vars$var, numeric_vars$label, ~ summarize_numeric_regional(data_teste, .x, .y))

latex_chunks <- list(
  overall_cat_data = kable(
    overall_cat_data,
    format = "latex",
    booktabs = TRUE,
    align = c("c", "l", "r"),
    col.names = c("Variável", "Categoria", "% válido"),
    caption = "Distribuição percentual (base completa)"
  ) %>%
    kable_styling(full_width = FALSE, latex_options = "hold_position") %>%
    collapse_rows(columns = 1, valign = "middle", latex_hline = "major") %>%
    unnumber_caption() %>%
    add_footnote(label = footnote_text, notation = "none") %>%
    wrap_resize(),
  overall_cat_teste = kable(
    overall_cat_teste,
    format = "latex",
    booktabs = TRUE,
    align = c("c", "l", "r"),
    col.names = c("Variável", "Categoria", "% válido"),
    caption = "Distribuição percentual (base de teste)"
  ) %>%
    kable_styling(full_width = FALSE, latex_options = "hold_position") %>%
    collapse_rows(columns = 1, valign = "middle", latex_hline = "major") %>%
    unnumber_caption() %>%
    add_footnote(label = footnote_text, notation = "none") %>%
    wrap_resize(),
  regional_cat_data = kable(
    regional_cat_data,
    format = "latex",
    booktabs = TRUE,
    align = c("c", "l", rep("r", 5)),
    caption = "Distribuição percentual por macrorregião (base completa)"
  ) %>%
    kable_styling(
      latex_options = "hold_position",
      font_size = 8,
      full_width = FALSE
    ) %>%
    collapse_rows(columns = 1, valign = "middle", latex_hline = "major") %>%
    unnumber_caption() %>%
    add_footnote(label = footnote_text, notation = "none") %>%
    wrap_resize(),
  regional_cat_teste = kable(
    regional_cat_teste,
    format = "latex",
    booktabs = TRUE,
    align = c("c", "l", rep("r", 5)),
    caption = "Distribuição percentual por macrorregião (base de teste)"
  ) %>%
    kable_styling(
      latex_options = "hold_position",
      font_size = 8,
      full_width = FALSE
    ) %>%
    collapse_rows(columns = 1, valign = "middle", latex_hline = "major") %>%
    unnumber_caption() %>%
    add_footnote(label = footnote_text, notation = "none") %>%
    wrap_resize(),
  overall_num_data = kable(
    overall_num_data,
    format = "latex",
    booktabs = TRUE,
    align = c("c", rep("r", 8)),
    caption = "Estatísticas descritivas - base completa"
  ) %>%
    kable_styling(full_width = FALSE, latex_options = "hold_position") %>%
    collapse_rows(columns = 1, valign = "middle", latex_hline = "major") %>%
    unnumber_caption() %>%
    add_footnote(label = footnote_text, notation = "none") %>%
    wrap_resize(),
  overall_num_teste = kable(
    overall_num_teste,
    format = "latex",
    booktabs = TRUE,
    align = c("c", rep("r", 8)),
    caption = "Estatísticas descritivas - base de teste"
  ) %>%
    kable_styling(full_width = FALSE, latex_options = "hold_position") %>%
    collapse_rows(columns = 1, valign = "middle", latex_hline = "major") %>%
    unnumber_caption() %>%
    add_footnote(label = footnote_text, notation = "none") %>%
    wrap_resize(),
  regional_num_data = kable(
    regional_num_data,
    format = "latex",
    booktabs = TRUE,
    align = c("c", "c", rep("r", 8)),
    caption = "Estatísticas descritivas por macrorregião - base completa"
  ) %>%
    kable_styling(
      latex_options = "hold_position",
      font_size = 8,
      full_width = FALSE
    ) %>%
    collapse_rows(columns = 1, valign = "middle", latex_hline = "major") %>%
    unnumber_caption() %>%
    add_footnote(label = footnote_text, notation = "none") %>%
    wrap_resize(),
  regional_num_teste = kable(
    regional_num_teste,
    format = "latex",
    booktabs = TRUE,
    align = c("c", "c", rep("r", 8)),
    caption = "Estatísticas descritivas por macrorregião - base de teste"
  ) %>%
    kable_styling(
      latex_options = "hold_position",
      font_size = 8,
      full_width = FALSE
    ) %>%
    collapse_rows(columns = 1, valign = "middle", latex_hline = "major") %>%
    unnumber_caption() %>%
    add_footnote(label = footnote_text, notation = "none") %>%
    wrap_resize()
)

output_file <- "outputs/descriptive_tables.tex"
writeLines(paste(latex_chunks, collapse = "\n\n"), con = output_file)
message("Tabelas LaTeX salvas em ", output_file)
