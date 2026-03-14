# ===============================================
# Script: criar_dados1.R
# Objetivo: gerar o objeto `dados1` já limpo
# ===============================================

# Sys.setlocale("LC_ALL", "pt_BR.UTF-8") # use no Linux/Mac se necessário
options(encoding = "UTF-8")

library(tidyverse)
library(readxl)   # se a base for Excel
library(readr)    # se a base for CSV

# ===============================================
# 1. Ler a base original
# ===============================================
dados1 = read_excel(here("dados_egressos_completo_revisado.xlsx"),sheet="dados")
dicionario = read_excel(here("dados_egressos_completo_revisado.xlsx"),sheet="perguntas")

# ===============================================
# 2. Variáveis abertas de interesse
# ===============================================
variaveis_abertas <- c(
  "p17_dificuldades_dissertativa",
  "p18_estrategiasa_dissertativa",
  "p19_elementos_politica_dissertativa",
  "p20_impacto_indicadores_dissertativa",
  "p21_primeiros_passos_dissertativa",
  "p22_comentario_final_dissertativa"
)

# ===============================================
# 3. Padrões de respostas inúteis
# ===============================================
padroes_descartar <- c(
  "não se aplica", "n/a", "^\\.$", "sem resposta", "não sei$", "não sei responder",
  "sem opinião formada", "^não$", "^--$", "^na$", "sem comentário", "nada a comentar",
  "os comentários anteriores englobam o que tinha a dizer", "não desejo",
  "parabéns pela iniciativa", "do feijão com arroz", "^não\\.$", "^não!$", "^nada$",
  "por enquanto não, estou na coordenação há pouco tempo",
  "áudio", "telefone pessoal", "considero um importante testemunho",
  "Se quiserem entrar em contato direto comigo",
  "estarei à disposição para mandar um áudio bem objetivo e sucinto",
  "Professor Marcos Caron: (065 (99981-8901)"
)

padroes_descartar <- c(
  "não se aplica", "n/a", "^\\.$", "sem resposta", "não sei\\.?$", "não sei responder",
  "sem opinião formada", "^não([.!])?$", "^--$", "^na$", "sem comentário", "nada a comentar",
  "os comentários anteriores englobam o que tinha a dizer", "não desejo",
  "parabéns pela iniciativa", "do feijão com arroz", "^nada$",
  "por enquanto não, estou na coordenação há pouco tempo",
  "áudio", "telefone pessoal", "considero um importante testemunho",
  "se quiserem entrar em contato direto comigo",
  "estarei à disposição para mandar um áudio bem objetivo e sucinto",
  "Professor Marcos Caron: \\(065 \\(99981-8901\\)"
)
regex_descartar <- paste(padroes_descartar, collapse = "|")

regex_descartar <- paste(padroes_descartar, collapse = "|")

# ===============================================
# 4. Criar dados1 com pré-limpeza
# ===============================================
dados1 <- dados1 %>%
  select(all_of(variaveis_abertas)) %>%
  mutate(across(
    everything(),
    ~ str_squish(str_to_lower(as.character(.x)))   # normalizar
  )) %>%
  mutate(across(
    everything(),
    ~ if_else(str_detect(.x, regex(regex_descartar, ignore_case = TRUE)),
              NA_character_, .x)                   # remover inúteis
  ))


# ===============================================
# 5. Salvar em RDS para usar no pipeline
# ===============================================
saveRDS(dados1, "dados1.rds")
cat("✅ Arquivo 'dados1.rds' criado com sucesso!\n")
