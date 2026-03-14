# --------------------------------------------------------------
# Nuvem de Bigramas (sempre lemma, com/sem stopwords)
# --------------------------------------------------------------
nuvem_bigramas <- function(tokens,
                           metodo = c("snowball", "iso", "nenhum"),
                           min_freq = 2, max_words = 100, palette = "Dark2") {
  metodo <- match.arg(metodo)
  stopwords <- criar_stopwords(metodo)
  
  tokens_f <- tokens %>%
    dplyr::filter(!is.na(lemma), lemma != "")
  
  if (metodo != "nenhum" && length(stopwords) > 0) {
    tokens_f <- tokens_f %>%
      dplyr::filter(!(tolower(lemma) %in% stopwords))
  }
  
  bigramas <- tokens_f %>%
    dplyr::mutate(next_word = dplyr::lead(lemma, 1)) %>%
    dplyr::filter(!is.na(next_word)) %>%
    dplyr::mutate(bigrama = paste(lemma, next_word)) %>%
    dplyr::count(bigrama, sort = TRUE) %>%
    dplyr::filter(n >= min_freq) %>%
    head(max_words)
  
  if (nrow(bigramas) == 0) {
    cat("⚠️ Nenhum bigrama disponível para a nuvem.\n\n")
    return(NULL)
  }
  
  par(mar = c(1, 1, 1, 1))
  wordcloud::wordcloud(
    words = bigramas$bigrama,
    freq = bigramas$n,
    min.freq = min_freq,
    max.words = max_words,
    random.order = FALSE,
    colors = RColorBrewer::brewer.pal(8, palette),
    scale = c(3, 0.8)
  )
}
