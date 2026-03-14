# --------------------------------------------------------------
# Função: clusterizar_louvain
# Objetivo: aplicar clusterização Louvain nos embeddings Doc2Vec
# --------------------------------------------------------------


clusterizar_louvain <- function(embeddings, resolution = 1) {
  if (is.null(embeddings) || nrow(embeddings) == 0) {
    cat("⚠️ Nenhum embedding disponível para clusterização\n\n")
    return(NULL)
  }
  
  # Similaridade por cosseno [-1,1]
  sim_matrix <- text2vec::sim2(embeddings, embeddings, method = "cosine", norm = "l2")
  
  # Reescala [-1,1] → [0,1]
  sim_matrix <- (sim_matrix + 1) / 2
  
  # Grafo não-direcional
  g <- igraph::graph_from_adjacency_matrix(sim_matrix, mode = "undirected",
                                           weighted = TRUE, diag = FALSE)
  
  # Louvain
  cl <- igraph::cluster_louvain(g, weights = igraph::E(g)$weight, resolution = resolution)
  
  list(
    clusters     = igraph::membership(cl),
    modularity   = igraph::modularity(cl),
    num_clusters = length(unique(igraph::membership(cl))),
    graph        = g
  )
}

# ============================================================
# Função para gerar resumo clusters + exemplos
# ============================================================
gerar_resumo_clusters <- function(cluster_df, dados_texto, dim, n_exemplos = 2, coluna_texto = "text_original") {
  # Juntar clusters com textos originais
  cluster_textos <- cluster_df %>%
    left_join(dados_texto, by = "doc_id")
  
  # Resumo por cluster (quantidade de docs + dimensão)
  tabela_clusters <- cluster_textos %>%
    group_by(cluster) %>%
    summarise(n_docs = n(), .groups = "drop") %>%
    mutate(dim = dim) %>%
    select(dim, cluster, n_docs)
  
  # Selecionar exemplos
  exemplos_clusters <- cluster_textos %>%
    group_by(cluster) %>%
    group_modify(~ {
      col_txt <- as.character(.x[[coluna_texto]])
      col_txt <- col_txt[!is.na(col_txt) & col_txt != ""]
      if (length(col_txt) == 0) {
        tibble(exemplos = "Sem exemplos disponíveis")
      } else {
        tibble(exemplos = sample(col_txt, min(n_exemplos, length(col_txt))))
      }
    }) %>%
    ungroup() %>%
    mutate(dim = dim)
  
  return(list(
    tabela = tabela_clusters,
    exemplos = exemplos_clusters
  ))
}

