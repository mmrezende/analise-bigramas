grafo_bigramas <- function(tokens,
                           usar = c("lemma", "texto"),
                           metodo = c("snowball", "iso", "nenhum"),
                           min_freq = 2) {
  usar <- match.arg(usar)
  metodo <- match.arg(metodo)
  
  # Stopwords
  stopwords <- criar_stopwords(metodo)
  
  tokens_f <- tokens %>%
    dplyr::filter(!is.na(!!sym(usar)), !!sym(usar) != "")
  
  if (metodo != "nenhum" && length(stopwords) > 0) {
    tokens_f <- tokens_f %>%
      dplyr::filter(!(!!sym(usar) %in% stopwords))
  }
  
  if (nrow(tokens_f) == 0) {
    cat("⚠️ Nenhum token válido para grafo\n\n")
    return(NULL)
  }
  
  # Criar bigramas de forma robusta
  bigramas <- tokens_f %>%
    dplyr::arrange(doc_id, sentence_id, paragraph_id, token_id) %>%
    dplyr::mutate(nextword = dplyr::lead(!!sym(usar))) %>%
    dplyr::filter(!is.na(nextword)) %>%
    dplyr::count(word1 = !!sym(usar), word2 = nextword, sort = TRUE) %>%
    dplyr::filter(n >= min_freq)
  
  if (nrow(bigramas) == 0) {
    cat("⚠️ Nenhum bigrama encontrado\n\n")
    return(NULL)
  }
  
  # Criar grafo
  g <- igraph::graph_from_data_frame(bigramas)
  
  # Calcular grau
  grau <- igraph::degree(g, mode = "all")
  V(g)$size <- scales::rescale(grau, to = c(4, 15))
  V(g)$color <- "skyblue"
  
  # Tabela de nós
  tabela_nos <- tibble::tibble(
    termo = names(grau),
    grau = grau
  ) %>% arrange(desc(grau))
  
  print(knitr::kable(
    tabela_nos,
    caption = "Tabela de nós por grau",
    align = "c"
  ))
  
  # Retornar grafo para visualização
  ggraph::ggraph(g, layout = "fr") +
    ggraph::geom_edge_link(aes(width = n), alpha = 0.3) +
    ggraph::geom_node_point(aes(size = grau), color = "darkblue", alpha = 0.7) +
    ggraph::geom_node_text(aes(label = name), repel = TRUE, size = 3) +
    theme_minimal() +
    labs(title = paste("Grafo de bigramas -", usar, "-", metodo)) +
    theme(legend.position = "none")
}
