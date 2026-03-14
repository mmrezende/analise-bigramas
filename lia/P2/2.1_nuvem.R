nuvem_geral <- function(tokens,
                        metodo = c("snowball", "iso", "nenhum"),
                        palette = "Dark2",
                        min_freq = 1, max_words = 100) {
  metodo <- match.arg(metodo)
  stopwords <- criar_stopwords(metodo)
  
  palavras <- tokens$lemma
  palavras <- palavras[!is.na(palavras) & palavras != ""]
  
  if (metodo != "nenhum" && length(stopwords) > 0) {
    palavras <- palavras[!(tolower(palavras) %in% stopwords)]
  }
  
  freq <- table(palavras)
  freq <- sort(freq, decreasing = TRUE)
  freq <- freq[freq >= min_freq]
  
  if (length(freq) == 0) {
    cat("⚠️ Nenhuma palavra disponível para a nuvem.<br>\n\n")
    plot.new()
    text(0.5, 0.5, "Nenhuma palavra encontrada", cex = 1.2)
    return(invisible(NULL))
  }
  
  par(mar = c(1, 1, 1, 1))
  wordcloud::wordcloud(
    words = names(freq),
    freq = as.numeric(freq),
    min.freq = min_freq,
    max.words = max_words,
    random.order = FALSE,
    colors = RColorBrewer::brewer.pal(8, palette),
    scale = c(4, 0.8)
  )
}
