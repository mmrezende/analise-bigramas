nuvem_bigramas <- function(tokens,
                           metodo = c("snowball"),
                           min_freq = 1,
                           max_words = 100,
                           palette = "Dark2") {
  metodo <- match.arg(metodo)
  stopwords <- criar_stopwords(metodo)
  
  tokens_f <- tokens %>%
    dplyr::filter(!is.na(lemma), lemma != "") %>%
    dplyr::filter(!(tolower(lemma) %in% stopwords))
  
  bigramas <- tokens_f %>%
    dplyr::group_by(doc_id) %>%
    dplyr::mutate(next_word = dplyr::lead(lemma, 1)) %>%
    dplyr::ungroup() %>%
    dplyr::filter(!is.na(next_word)) %>%
    dplyr::mutate(bigrama = paste(lemma, next_word)) %>%
    dplyr::count(bigrama, sort = TRUE) %>%
    dplyr::filter(n >= 1) %>%         # sempre aceita freq=1
    head(max_words)
  
  if (nrow(bigramas) == 0) {
    warning("❌ Nenhum bigrama disponível para a nuvem (snowball).")
    plot.new()
    text(0.5, 0.5, "Nenhum bigrama encontrado", cex = 1.2)
    return(invisible(NULL))
  }
  
  par(mar = c(1, 1, 1, 1))
  wordcloud::wordcloud(
    words = bigramas$bigrama,
    freq = bigramas$n,
    min.freq = 1,        # garante que até freq=1 aparece
    max.words = max_words,
    random.order = FALSE,
    colors = RColorBrewer::brewer.pal(8, palette),
    scale = c(3, 0.8)
  )
}
