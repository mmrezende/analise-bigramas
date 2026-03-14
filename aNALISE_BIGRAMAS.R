library(readxl)
library(dplyr)
library(tidytext)
library(tidyr)
library(stringr)
library(stopwords)
library(ggplot2)
library(igraph)
library(ggraph)
library(topicmodels)

options(lifecycle_verbosity = "quiet")

# importar dados
df <- read_excel(
  "./PRONON.xlsx",
  .name_repair = "minimal",
  na = c("", "NA", "N/A", "NULL", "<NA>")
)

cabecalho <- as.character(unlist(df[1, ], use.names = FALSE))
cabecalho_vazio <- is.na(cabecalho) | str_trim(cabecalho) == ""
cabecalho[cabecalho_vazio] <- paste0("col_", which(cabecalho_vazio))
names(df) <- make.unique(cabecalho)
df <- df[-1, ]

dados <- data.frame(
  id = 1:nrow(df),
  titulo = tolower(as.character(df$TÍTULO))
) %>%
  mutate(titulo = str_squish(titulo)) %>%
  filter(!is.na(titulo), titulo != "")

####Bigramas
bigramas <- dados %>%
  unnest_tokens(bigrama, titulo, token = "ngrams", n = 2)

bigramas <- bigramas %>%
  separate(bigrama, c("p1","p2"), sep = " ")


# Remove NAs from bigramas before filtering stopwords
bigramas <- bigramas %>%
  filter(!is.na(p1), !is.na(p2)) %>%
  filter(!p1 %in% stopwords("pt"),
         !p2 %in% stopwords("pt"))


# Remove NAs from pares before graph creation
pares <- bigramas %>%
  count(p1, p2, sort = TRUE) %>%
  filter(!is.na(p1), !is.na(p2))

pares <- pares %>%
  filter(n >= 5)

grafo <- graph_from_data_frame(pares)

suppressWarnings({
  ggraph(grafo, layout = "fr") +
    geom_edge_link(aes(width = n), alpha = 0.4) +
    geom_node_point(size = 4) +
    geom_node_text(aes(label = name), repel = TRUE) +
    theme_void() +
    labs(title = "Rede de palavras dos títulos")
})

####Cluster títulos

dtm <- dados %>%
  unnest_tokens(word, titulo) %>%
  filter(!word %in% stopwords("pt")) %>%
  count(id, word) %>%
  cast_dtm(id, word, n)

mat <- as.matrix(dtm)

dist_mat <- dist(mat)

hc <- hclust(dist_mat)

plot(hc,
     main = "Clusters de títulos",
     xlab = "",
     sub = "")

####Descobrir temas
lda <- LDA(dtm, k = 6, control = list(seed = 1234))

topicos <- tidy(lda, matrix = "beta")

t1 = topicos %>%
  group_by(topic) %>%
  slice_max(beta, n = 8) %>%
  ungroup() %>%
  arrange(topic, -beta)

t1

#Grafico dos tópicos

suppressWarnings({
  topicos %>%
    group_by(topic) %>%
    slice_max(beta, n = 6) %>%
    ungroup() %>%
    mutate(term_topico = reorder_within(term, beta, topic)) %>%
    ggplot(aes(beta, term_topico)) +
    geom_col() +
    facet_wrap(~topic, scales = "free") +
    scale_y_discrete(labels = function(x) gsub("___.*$", "", x)) +
    labs(
      title = "Principais palavras por tópico",
      x = "Importância",
      y = ""
    )
})
