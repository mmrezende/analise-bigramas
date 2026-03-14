grafo_bigramas_grau <- function(tokens, metodo, usar = c("lemma", "token"),
                                nome_figura, var_str, titulo) {
  usar <- match.arg(usar)  # 🔒 só permite lemma ou token
  
  # Verificação explícita
  if (!usar %in% c("lemma", "token")) {
    stop("❌ O argumento 'usar' deve ser 'lemma' ou 'token'.")
  }
  
  # Garantir que a coluna existe
  if (!usar %in% colnames(tokens)) {
    stop(paste("❌ Coluna", usar, "não encontrada em tokens."))
  }
  
  # Filtrar tokens válidos
  toks <- tokens %>%
    filter(!is.na(!!sym(usar)), !!sym(usar) != "") %>%
    filter(!(tolower(!!sym(usar)) %in% criar_stopwords(metodo)))
  
  if (nrow(toks) < 2) return(NULL)
  
  # Criar bigramas (sem doc_id)
  bigramas <- toks %>%
    group_by(doc_id) %>%
    mutate(ordem = row_number()) %>%
    arrange(doc_id, ordem) %>%
    mutate(next_word = lead(!!sym(usar))) %>%
    filter(!is.na(next_word)) %>%
    count(word1 = !!sym(usar), word2 = next_word, sort = TRUE) %>%
    ungroup() %>%
    select(word1, word2, n) %>%   # 🔒 só palavras, nunca doc_id
    filter(str_detect(word1, "^[[:alpha:]]+$"),
           str_detect(word2, "^[[:alpha:]]+$"),
           !str_detect(word1, "^[0-9]+$"),
           !str_detect(word2, "^[0-9]+$"))
  
  if (nrow(bigramas) == 0) return(NULL)
  
  # Criar grafo
  g <- graph_from_data_frame(bigramas)
  
  # Calcular grau
  grau <- degree(g, mode = "all")
  V(g)$grau <- grau
  
  # Plot
  p <- ggraph(g, layout = "fr") +
    geom_edge_link(edge_colour = "lightblue",
                   arrow = arrow(type = "closed", length = unit(.15, "inches"))) +
    geom_node_point(aes(size = grau), color = "red") +
    geom_node_text(aes(label = name), repel = TRUE) +
    scale_size(range = c(3, 12), name = "Grau") +
    theme_void() +
    ggtitle(paste("Grafo de Bigramas -", titulo,
                  sprintf("(usar = %s, stopwords = %s)", usar, metodo)))
  
  salvar_grafo_p2(p, nome_figura, titulo, var_str)
  
  return(list(grafo = g, bigramas = bigramas))
}
