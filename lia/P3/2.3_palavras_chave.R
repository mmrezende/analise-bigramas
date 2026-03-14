palavras_chave <- function(tokens, metodo = c("snowball", "iso", "nenhum"),
                           top_n = 15) {
  metodo <- match.arg(metodo)
  stopwords <- criar_stopwords(metodo)
  
  tokens_f <- tokens %>%
    dplyr::filter(!is.na(lemma), lemma != "")
  
  if (length(stopwords) > 0) {
    tokens_f <- tokens_f %>%
      dplyr::filter(!(lemma %in% stopwords))
  }
  
  key <- udpipe::keywords_rake(
    x = tokens_f,
    term = "lemma",
    group = c("doc_id", "paragraph_id", "sentence_id"),
    relevant = tokens_f$upos %in% c("NOUN", "ADJ"),
    ngram_max = 3
  ) %>%
    dplyr::arrange(desc(rake)) %>%
    head(top_n) %>%
    dplyr::select(keyword, ngram, freq, rake)
  
  # 🔹 Sempre tibble
  if (nrow(key) == 0) {
    return(tibble::tibble(keyword = character(),
                          ngram = integer(),
                          freq = integer(),
                          rake = numeric()))
  }
  
  return(key)
}



palavras_chave_debug <- function(tokens, top_n = 15) {
  tokens_f <- tokens %>%
    dplyr::filter(!is.na(lemma), lemma != "")
  
  key <- udpipe::keywords_rake(
    x = tokens_f,
    term = "lemma",
    group = c("doc_id", "paragraph_id", "sentence_id"),
    relevant = tokens_f$upos %in% c("NOUN", "ADJ"),
    ngram_max = 3
  )
  
  cat("Dimensão inicial dos tokens:", nrow(tokens), "\n")
  cat("Após filtro de lemas válidos:", nrow(tokens_f), "\n")
  cat("Tokens relevantes (NOUN/ADJ):", sum(tokens_f$upos %in% c("NOUN", "ADJ")), "\n")
  cat("Número de keywords extraídas:", nrow(key), "\n")
  
  head(key, top_n)
}
