# --------------------------------------------------------------
# 3_doc2vec.R - Função genérica para Doc2Vec
# --------------------------------------------------------------

if (!require(word2vec)) install.packages("word2vec")
if (!require(doc2vec)) install.packages("doc2vec")

library(word2vec)
library(doc2vec)
library(dplyr)

# --------------------------------------------------------------
# Função: treinar_doc2vec
# Entrada:
#   dados_texto -> data.frame com colunas (doc_id, text)
#   vector_size -> dimensão do embedding
#   iter        -> número de iterações
#   window      -> tamanho da janela de contexto
# Saída:
#   lista com embeddings (documentos) + modelo
# Função: escolher melhor dimensão
# ============================================================
# Função: escolher_melhor_dim
# Objetivo: escolher a melhor dimensão com base em várias métricas
# ============================================================
escolher_melhor_dim <- function(metricas) {
  metricas <- metricas %>%
    mutate(
      score_total = (
        scales::rescale(modularidade, to = c(0,1), na.rm = TRUE) +
          scales::rescale(silhouette, to = c(0,1), na.rm = TRUE) +
          (1 - scales::rescale(dbi, to = c(0,1), na.rm = TRUE)) +
          scales::rescale(entropia_norm, to = c(0,1), na.rm = TRUE)
      ) / 4
    )
  
  melhor <- metricas %>%
    arrange(desc(score_total)) %>%
    slice(1)
  
  invisible(melhor)  # não imprime no relatório
}

# --------------------------------------------------------------
treinar_doc2vec <- function(dados_texto, vector_size = 50, iter = 200, window = 10) {
  # 1. Garantir que as colunas necessárias existem
  if (!all(c("doc_id", "text") %in% colnames(dados_texto))) {
    stop("dados_texto deve ter colunas 'doc_id' e 'text'")
  }
  
  # 2. Remover documentos vazios
  dados_texto <- dados_texto %>%
    filter(!is.na(text), text != "")
  
  if (nrow(dados_texto) == 0) {
    warning("⚠️ Nenhum documento válido para treinar Doc2Vec")
    return(list(embeddings = matrix(0,0,0), model = NULL))
  }
  
  # 3. Treinar Word2Vec para embeddings de palavras
  w2v <- word2vec(
    x = dados_texto$text,
    dim = vector_size,
    iter = iter,
    window = window,
    min_count = 1,
    lr = 0.05,
    threads = 2
  )
  
  emb <- as.matrix(w2v)
  
  # 4. Treinar Paragraph2Vec (Doc2Vec)
  model <- paragraph2vec(
    x = dados_texto,
    type = "PV-DBOW",
    dim = vector_size,
    iter = iter * 5,    # mais iterações para estabilidade
    window = window,
    min_count = 1,
    lr = 0.05,
    threads = 2,
    embeddings = emb
  )
  
  embeddings <- as.matrix(model)
  
  # 5. Retornar resultados
  list(
    embeddings = embeddings,
    model = model
  )
}


