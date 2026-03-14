# --------------------------------------------------------------
# Top Palavras (sempre lemma, com/sem stopwords)
# --------------------------------------------------------------
top_palavras <- function(tokens,
                         metodo = c("snowball", "iso", "nenhum"),
                         min_freq = 2, top_n = 20) {
  metodo <- match.arg(metodo)
  stopwords <- criar_stopwords(metodo)
  
  tokens_f <- tokens %>%
    dplyr::filter(!is.na(lemma), lemma != "")
  
  if (metodo != "nenhum" && length(stopwords) > 0) {
    tokens_f <- tokens_f %>%
      dplyr::filter(!(tolower(lemma) %in% stopwords))
  }
  
  freq <- tokens_f %>%
    dplyr::count(lemma, sort = TRUE) %>%
    dplyr::filter(n >= min_freq) %>%
    head(top_n)
  
  if (nrow(freq) == 0) {
    cat("⚠️ Nenhuma palavra encontrada.\n\n")
    return(NULL)
  }
  
  ggplot2::ggplot(freq, ggplot2::aes(x = reorder(lemma, n), y = n)) +
    ggplot2::geom_col(fill = "steelblue") +
    ggplot2::coord_flip() +
    ggplot2::labs(
      title = paste(top_n, "palavras mais frequentes (",
                    ifelse(metodo == "nenhum", "sem remoção de stopwords", "com remoção de stopwords"), ")", sep = " "),
      x = "Palavra", y = "Frequência"
    )+
    scale_y_continuous(breaks = seq(0, max(freq$n), by = 1)) 
}


# --------------------------------------------------------------
# Top bigramas
# --------------------------------------------------------------
# --------------------------------------------------------------
# Top bigramas (com remoção de stopwords antes da formação)
# --------------------------------------------------------------
# --------------------------------------------------------------
# Top Bigramas (com e sem remoção de stopwords)
# --------------------------------------------------------------
# --------------------------------------------------------------
# Top Bigramas (sempre lemma, com/sem stopwords)
# --------------------------------------------------------------
top_bigramas <- function(tokens, metodo = c("snowball", "iso", "nenhum"), top_n = 20) {
  metodo <- match.arg(metodo)
  stopwords <- criar_stopwords(metodo)
  
  bigramas <- tokens %>%
    dplyr::filter(!is.na(lemma), lemma != "") %>%
    dplyr::mutate(next_lemma = dplyr::lead(lemma)) %>%
    dplyr::filter(!is.na(next_lemma),
                  !(lemma %in% stopwords),
                  !(next_lemma %in% stopwords)) %>%
    dplyr::mutate(bigrama = paste(lemma, next_lemma)) %>%
    dplyr::count(bigrama, sort = TRUE) %>%
    head(top_n)
  
  if (nrow(bigramas) == 0) {
    cat("⚠️ Nenhum bigrama encontrado\n\n")
    return(NULL)
  }
  
  ggplot(bigramas, aes(x = reorder(bigrama, n), y = n)) +
    geom_col(fill = "steelblue") +
    coord_flip() +
    scale_y_continuous(breaks = seq(0, max(bigramas$n), by = 1)) +  # ✅ usa o objeto certo
    labs(
      title = paste(top_n, "bigramas mais frequentes (",
                    ifelse(metodo == "nenhum", "sem remoção de stopwords", "com remoção de stopwords"), ")", sep = " "),
      x = "Bigrama", y = "Frequência"
    )+
    theme_minimal()
}

