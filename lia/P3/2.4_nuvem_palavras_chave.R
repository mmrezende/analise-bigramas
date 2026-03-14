# --------------------------------------------------------------
# Nuvem de Palavras-chave (RAKE)
# --------------------------------------------------------------
nuvem_palavras_chave <- function(tokens, metodo = c("snowball", "iso", "nenhum"),
                                 top_n = 50, palette = "Dark2") {
  metodo <- match.arg(metodo)
  
  # extrair keywords via RAKE
  chaves <- palavras_chave(tokens, metodo = metodo, top_n = top_n)
  
  if (is.null(chaves) || nrow(chaves) == 0) {
    cat("⚠️ Nenhuma palavra-chave encontrada\n\n")
    return(NULL)
  }
  
  # garantir que temos colunas keyword e freq
  if (!"freq" %in% colnames(chaves)) {
    # RAKE do udpipe às vezes não retorna freq diretamente
    chaves$freq <- ifelse("freq" %in% colnames(chaves), chaves$freq, 1)
  }
  
  par(mar = c(1,1,1,1))
  wordcloud::wordcloud(
    words = chaves$keyword,
    freq = chaves$freq,
    min.freq = 1,
    random.order = FALSE,
    colors = RColorBrewer::brewer.pal(8, palette),
    scale = c(4, 0.8)
  )
}
