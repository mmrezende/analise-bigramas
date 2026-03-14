# --------------------------------------------------------------
# Preparar dados - tokenização e lematização com UDPipe (versão consolidada)
# --------------------------------------------------------------
preparar_variavel <- function(dados, variavel, modelo_pt, padroes_descartar = NULL) {
  dados_var <- dados %>%
    dplyr::select(texto = !!rlang::sym(variavel)) %>%
    mutate(id = row_number()) %>%
    filter(!is.na(texto), texto != "") %>%
    mutate(
      texto_norm = str_squish(str_to_lower(texto)),
      texto = if_else(
        !is.null(padroes_descartar) & str_detect(texto_norm, str_c(padroes_descartar, collapse = "|")),
        NA_character_, texto
      )
    ) %>%
    filter(!is.na(texto))
  
  # Rodar UDPipe
  anotado <- udpipe::udpipe_annotate(modelo_pt, x = dados_var$texto, doc_id = dados_var$id)
  anotado <- as.data.frame(anotado)
  
  # Filtrar classes relevantes + limpar NAs
  tokens <- anotado %>%
    filter(upos %in% c("NOUN", "VERB", "ADJ", "ADV")) %>%
    filter(!is.na(lemma), lemma != "", !is.na(token), token != "") %>%
    select(doc_id, token, lemma, upos, paragraph_id, sentence_id)
  
  return(tokens)
}
