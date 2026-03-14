# ==============================================================
# Setup Parte II - Egressos
# ==============================================================
library(tidyverse)
library(here)
library(readxl)
library(knitr)
library(kableExtra)
library(janitor)
library(ggwordcloud)
library(tidytext)
library(tm)
library(stopwords)
library(textclean)
library(forcats)
library(scales)
library(glue)
library(igraph)
library(tidygraph)
library(ggraph)
library(udpipe)

theme_set(theme_minimal(base_family = "Arial"))

# --------------------------------------------------------------
# Contadores
# --------------------------------------------------------------
tabela_num_p2 <- 0
figura_num_p2 <- 0

# --------------------------------------------------------------
# Função: título estilizado para figuras
# --------------------------------------------------------------
titulo_figura <- function(texto, cor = "darkblue", tamanho = "20px") {
  cat(paste0(
    "<div style='text-align:center; color:", cor, 
    "; font-size:", tamanho, "; font-weight:bold; margin:10px 0;'>",
    texto,
    "</div>"
  ))
}

# --------------------------------------------------------------
# Exportar tabelas (Parte II)
# --------------------------------------------------------------
exportar_tabela_latex_p2 <- function(df, var_str, titulo, descricao = "", caption = NULL) {
  if (!is.data.frame(df)) return(NULL)
  
  tabela_num_p2 <<- tabela_num_p2 + 1
  
  out_dir <- "latex_p2"
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  
  file_name <- file.path(out_dir, paste0("tabela", tabela_num_p2, "_", var_str, ".tex"))
  
  df_fmt <- df %>%
    mutate(across(where(is.numeric),
                  ~ formatC(., format = "f", digits = 4, decimal.mark = ",")))
  
  # se caption foi passado, usa ele; senão monta com titulo + descricao
  caption_final <- if (!is.null(caption)) {
    paste0("Tabela ", tabela_num_p2, ": ", caption)
  } else {
    paste0("Tabela ", tabela_num_p2, ": ", titulo,
           ifelse(descricao != "", paste0(" – ", descricao), ""))
  }
  
  latex_code <- knitr::kable(df_fmt, format = "latex", booktabs = TRUE,
                             caption = caption_final, align = "c") %>%
    kableExtra::kable_styling(latex_options = "HOLD_position")
  writeLines(latex_code, file_name)
  
  # Mostrar tabela no relatório (HTML)
  kbl(df_fmt, caption = caption_final, align = "c", format = "html") %>%
    kable_styling(full_width = FALSE)
  
  cat("<button onclick=\"this.nextElementSibling.style.display=this.nextElementSibling.style.display==='none'?'block':'none'\">Mostrar/ocultar LaTeX</button>\n")
  cat("<pre style='display:none'><code>")
  cat(latex_code)
  cat("</code></pre>\n")
}

# --------------------------------------------------------------
# Salvar figuras (Parte II)
# --------------------------------------------------------------
salvar_figura_p2 <- function(grafico, var_str, titulo, descricao = "") {
  figura_num_p2 <<- figura_num_p2 + 1
  
  out_dir <- "figuras_p2"
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  
  file_name <- file.path(out_dir, paste0("figura", figura_num_p2, "_", var_str, ".jpg"))
  
  if (inherits(grafico, "ggplot")) {
    ggsave(file_name, plot = grafico, width = 7, height = 5, dpi = 300)
  } else if (inherits(grafico, "recordedplot")) {
    jpeg(file_name, width = 800, height = 600, res = 120)
    replayPlot(grafico)
    dev.off()
  }
  
  titulo_figura(paste0("Figura ", figura_num_p2, ": ", titulo,
                       ifelse(descricao != "", paste0(" – ", descricao), "")),
                cor = "darkblue", tamanho = "22px")
  print(grafico)
  cat("📂 Figura exportada para:", file_name, "\n\n")
}

# --------------------------------------------------------------
# Garantir modelo UDPipe (Portuguese Bosque)
# --------------------------------------------------------------
modelo_file <- "portuguese-bosque-ud-2.5-191206.udpipe"

if (!file.exists(modelo_file)) {
  message("⬇️ Baixando modelo UDPipe (Portuguese Bosque)...")
  ud_model <- udpipe_download_model(language = "portuguese", model_dir = ".", overwrite = FALSE)
  modelo_file <- ud_model$file_model
}

# carregar modelo
modelo_udpipe <- udpipe_load_model(modelo_file)


# --------------------------------------------------------------
# Função: criar stopwords customizadas
# --------------------------------------------------------------
criar_stopwords <- function(metodo = c("snowball", "iso", "nenhum")) {
  metodo <- match.arg(metodo)
  
  if (metodo == "snowball") {
    base <- stopwords::stopwords("pt", source = "snowball")
  } else if (metodo == "iso") {
    base <- stopwords::stopwords("pt")
  } else {
    base <- character(0)
  }
  
  extras <- c(
    "egresso", "egressos", "egressa", "egressas", "egr",
    "exaluno", "ex-aluno", "ex aluno",
    "exalunos", "ex-alunos", "ex alunos",
    "exaluna", "ex-aluna", "ex aluna",
    "exalunas", "ex-alunas", "ex alunas"
  )
  
  unique(c(base, extras))
}


# Alias para salvar grafos (usa salvar_figura_p2 internamente)
salvar_grafo_p2 <- function(grafico, nome_figura, titulo, var_str, descricao = "") {
  salvar_figura_p2(grafico, var_str, titulo, descricao)
}
