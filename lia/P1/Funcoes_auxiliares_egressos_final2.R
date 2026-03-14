
# Carregamento de pacotes
library(tidyverse)
library(knitr)
library(kableExtra)
library(janitor)
library(ggwordcloud)
library(tidytext)
library(tm)
library(stopwords)
library(textclean)
library(forcats)
library(scales)
library(glue)
library(ggplot2)
library(stringr)
theme_set(theme_minimal(base_family = "Arial"))

# Contadores para tabelas, figuras e quadros
contador_fig <- 0
contador_tab <- 0
contador_quad <- 0

fig_nums <- function(caption) paste0("Figura ", {contador_fig <<- contador_fig + 1; contador_fig}, ": ", caption)
table_nums <- function(caption) paste0("Tabela ", {contador_tab <<- contador_tab + 1; contador_tab}, ": ", caption)
quadro_nums <- function(caption) paste0("Quadro ", {contador_quad <<- contador_quad + 1; contador_quad}, ": ", caption)

# Tratamento de texto
trat <- function(input){
  aux <- tolower(input)
  aux <- gsub("[[:punct:]]+", " ", aux)
  aux <- gsub("[[:digit:]]+", " ", aux)
  aux <- stripWhitespace(aux)
  return(aux)
}

# Tabela com totais
cria_tabela_com_totais <- function(variavel, titulo, casas_decimais, var = NULL, nome_var = NULL) {
  if (!is.null(nome_var) && is.null(var)) var <- nome_var

  if (!is.null(var) && var == "p2_ano_graduacao") {
    variavel <- factor(variavel, levels = rev(2014:2025))
  }

  a1 <- table(variavel) %>%
    data.frame() %>%
    mutate(freq_relativa = round(Freq / sum(Freq), casas_decimais)) %>%
    janitor::adorn_totals("row") %>%
    mutate(freq_percentual = label_percent(decimal.mark = ",", accuracy = 0.01)(freq_relativa)) %>%
    dplyr::select(-freq_relativa)

  r <- kbl(
    a1,
    caption = table_nums(titulo),
    col.names = c("Categoria", "N", "%"),
    format = "html"
  ) %>%
    kable_styling(full_width = FALSE)

  return(r)
}

# GrC!fico horizontal
cria_grafico_horizontal <- function(tabela, titulo, tamanho_rotulo, tipo_frequencia, niveis_desejados,cor, var = NULL) {
  if ("Freq" %in% names(tabela)) {
    tabela$Freq <- unlist(tabela$Freq)
  }
  if ("freq_relativa" %in% names(tabela)) {
    tabela$freq_relativa <- unlist(tabela$freq_relativa)
  }
  if (tipo_frequencia == "absoluta") {
    if (!"variavel" %in% names(tabela)) {
      tabela$variavel <- factor(rownames(tabela))
    }
    tabela$variavel <- factor(tabela$variavel)
    y <- tabela$Freq
    rotulo_barras <- tabela$Freq
    rotulo_y <- "Frequências absolutas"
  } else {
    y <- tabela$freq_relativa * 100
    rotulo_barras <- tabela$freq_percentual
    rotulo_y <- "Frequências percentuais (%)"
  }

  if (!is.null(niveis_desejados)) {
  tabela$variavel <- forcats::fct_relevel(tabela$variavel, niveis_desejados)
}

tabela$variavel <- forcats::fct_rev(tabela$variavel)
  posicao_texto <- y + max(y, na.rm = TRUE) * 0.01

  ggplot(tabela, aes(x = variavel, y = y)) +
    geom_bar(stat = "identity", fill = cor, width = 0.7) +
    geom_text(aes(y = posicao_texto, label = rotulo_barras), hjust = 0) +
    coord_flip(clip = "off") +
    ylab(rotulo_y) +
    xlab("") +
    ggtitle(stringr::str_wrap(titulo, width = 65)) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 12),
      plot.margin = margin(5.5, 40, 5.5, 5.5)
    ) +
    scale_x_discrete(labels = function(x) stringr::str_wrap(x, width = tamanho_rotulo)) +
    expand_limits(y = max(posicao_texto) * 1.05)
}

# Nuvem de palavras
cria_nuvem_palavras <- function(text_data, titulo) {
  df_nuvem <- data.frame(text = text_data) %>%
    unnest_tokens(word, text) %>%
    filter(nchar(word) > 2) %>%
    filter(!word %in% stopwords::stopwords("pt")) %>%
    count(word, sort = TRUE)

  if (nrow(df_nuvem) == 0) {
    warning(glue::glue(">>> Nuvem de palavras vazia para: {titulo}"))
    return(ggplot() + ggtitle(paste("Sem palavras relevantes para:", titulo)))
  }

  ggplot(df_nuvem, aes(label = word, size = n)) +
    geom_text_wordcloud_area(color = "deeppink3") +
    scale_size_area(max_size = 20) +
    theme_minimal() +
    ggtitle(stringr::str_wrap(titulo, 65))
}

# AnC!lise de mC:ltiplas respostas com grC!fico
analisa_multiplas_respostas_com_grafico <- function(vetor_respostas, titulo, categorias = NULL, var = NULL) {
  niveis_desejados <- categorias

  if (all(is.na(vetor_respostas))) {
    warning("Todas as respostas sC#o NA")
    return(NULL)
  }

  respostas_sep <- vetor_respostas %>%
    na.omit() %>%
    strsplit(",\\s*") %>%
    unlist() %>%
    trimws()

  if (length(respostas_sep) == 0) {
    warning("Sem respostas válidas após separação")
    return(NULL)
  }

  if (!is.null(categorias)) {
    respostas_sep <- factor(respostas_sep, levels = categorias)
  }

  tab <- data.frame(variavel = respostas_sep) %>%
    filter(!is.na(variavel)) %>%
    group_by(variavel) %>%
    summarise(Freq = n(), .groups = "drop") %>%
    mutate(
      freq_relativa = Freq / sum(Freq),
      freq_percentual = label_percent(accuracy = 0.01, decimal.mark = ",")(freq_relativa)
    )

  tabela <- kbl(
    tab %>% select(variavel, Freq, freq_percentual),
    caption = table_nums(titulo),
    col.names = c("Categorias", "N", "%")
  ) %>%
    kable_classic(full_width = FALSE, html_font = "Cambria") %>%
    kable_styling("striped", full_width = FALSE)

  grafico1 <- cria_grafico_horizontal(tab, titulo, tamanho_rotulo = 40, tipo_frequencia = "absoluta",niveis_desejados, cor = "orange")
  grafico2 <- cria_grafico_horizontal(tab, titulo, tamanho_rotulo = 40, tipo_frequencia = "percentual", niveis_desejados,cor = "darkgreen")

  return(list(tabela = tabela, grafico1 = grafico1, grafico2 = grafico2))
}


# Tabela sem totais (compatC-vel com chamadas antigas)
cria_tabela_sem_totais <- function(variavel = NULL, titulo, casas_decimais = 2,
                                   var = NULL, nome_var = NULL, dicionario = NULL) {
  # Compatibilidade com 'nome_var'
  if (is.null(var) && !is.null(nome_var)) var <- nome_var

  # Se variavel nC#o veio, tenta buscar no objeto global 'dados1' usando 'var'
  if (is.null(variavel) && !is.null(var) && exists("dados1", envir = .GlobalEnv)) {
    variavel <- get("dados1", envir = .GlobalEnv)[[var]]
  }

  # OrdenaC'C#o por dicionC!rio, se disponC-vel
  if (!is.null(var) && !is.null(dicionario) && "categorias" %in% names(dicionario)) {
    cat_str <- tryCatch(dicionario$categorias[dicionario$var == var], error = function(e) NA)
    if (!is.na(cat_str) && length(cat_str) > 0) {
      niv <- tryCatch(eval(parse(text = cat_str)), error = function(e) NULL)
      if (!is.null(niv)) variavel <- factor(variavel, levels = niv)
    }
  }

  # Caso especial para ano de graduaC'C#o
  if (!is.null(var) && var == "p2_ano_graduacao") {
    variavel <- factor(variavel, levels = rev(2014:2025))
  }

  
  # Tabela robusta (independente do nome da 1a coluna gerado pelo table())
  df_tab <- as.data.frame(table(variavel, useNA = "no"))
  # padroniza nomes
  if (ncol(df_tab) >= 2) {
    names(df_tab)[1] <- "Categoria"
    names(df_tab)[2] <- "N"  # normalmente C) 'Freq'
  } else if (ncol(df_tab) == 1) {
    names(df_tab)[1] <- "N"
    df_tab$Categoria <- "(sem categoria)"
    df_tab <- df_tab[, c("Categoria", "N")]
  }

  a1 <- df_tab |>
    dplyr::mutate(
      freq_relativa = ifelse(sum(N) > 0, N / sum(N), NA_real_),
      `%` = scales::label_percent(accuracy = 0.01, decimal.mark = ",")(freq_relativa)
    ) |>
    dplyr::select(Categoria, N, `%`)

  kableExtra::kbl(

    a1,
    caption = table_nums(titulo),
    col.names = c("Categoria", "N", "%"),
    format = "html"
  ) |>
    kableExtra::kable_styling(full_width = FALSE)
}
