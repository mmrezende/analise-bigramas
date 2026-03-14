# --------------------------------------------------------------
# Nuvem por cluster
# --------------------------------------------------------------
nuvem_por_cluster <- function(tokens, cluster_df, 
                              metodo = c("snowball", "iso", "nenhum"),
                              min_freq = 2, palette = "Dark2") {
  metodo <- match.arg(metodo)
  stopwords <- criar_stopwords(metodo)
  
  if (is.null(cluster_df) || nrow(cluster_df) == 0) {
    cat("Nenhum cluster disponível.\n\n")
    return(NULL)
  }
  
  tokens <- tokens %>%
    left_join(cluster_df, by = "doc_id")
  
  # 🔹 pega só clusters válidos (sem NA)
  clusters_validos <- sort(unique(na.omit(tokens$cluster)))
  
  for (cl in clusters_validos) {
    cat("\n\n### Cluster ", cl, "\n\n")
    
    cluster_tokens <- tokens %>%
      filter(cluster == cl, !is.na(lemma), lemma != "")
    
    if (length(stopwords) > 0) {
      cluster_tokens <- cluster_tokens %>%
        filter(!(lemma %in% stopwords))
    }
    
    freq <- cluster_tokens %>%
      count(lemma, sort = TRUE) %>%
      filter(n >= min_freq)
    
    if (nrow(freq) == 0) {
      cat("Nenhuma palavra encontrada no cluster ", cl, "\n\n")
      next
    }
    
    par(mar = c(1,1,1,1))
    wordcloud::wordcloud(
      words = freq$lemma,
      freq = freq$n,
      min.freq = min_freq,
      random.order = FALSE,
      colors = RColorBrewer::brewer.pal(8, palette),
      scale = c(4, 0.8)
    )
  }
}
