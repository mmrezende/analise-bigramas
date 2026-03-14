
# --------------------------------------------------------------
# Setup - Carregar pacotes
# --------------------------------------------------------------
library(cluster)
library(clusterCrit)
library(doc2vec)
library(dplyr)
library(entropy)
library(ggraph)
library(ggplot2)
library(igraph)
library(kableExtra)
library(knitr)
library(RColorBrewer)
library(stopwords)
library(text2vec)
library(tidygraph)
library(tidyr)
library(tidytext)
library(udpipe)
library(wordcloud)
library(word2vec)
library(scales)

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

# --------------------------------------------------------------
# Lista de palavras a descartar (exemplo)
# --------------------------------------------------------------
padroes_descartar <- c(
  "http", "https", "www", "com", "br",
  "img", "src", "figure", "table", "tab"
)

# --------------------------------------------------------------
# Função: formatar tabela (decimal vírgula, 4 casas)
# --------------------------------------------------------------
formatar_tabela <- function(df) {
  if (is.null(df) || !is.data.frame(df)) return(NULL)
  
  df %>%
    mutate(across(where(is.numeric),
                  ~ format(round(., 4), decimal.mark = ",", nsmall = 4)))
}


# --------------------------------------------------------------
# Contadores globais independentes
# --------------------------------------------------------------
tabela_num_p2 <- 0
figura_num_p2 <- 0
tabela_num_p3 <- 0
figura_num_p3 <- 0

# --------------------------------------------------------------
# Exportar tabelas (Parte II)
# --------------------------------------------------------------
exportar_tabela_latex_p2 <- function(df, tabela_num, var_str = NULL, titulo = "", caption = "") {
  if (!is.data.frame(df)) {
    message("⚠️ Objeto não é data.frame, ignorado em exportar_tabela_latex_p2")
    return(NULL)
  }
  
  out_dir <- "latex_p2"
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  
  if (is.null(var_str) || var_str == "") var_str <- "variavel"
  
  file_name <- file.path(out_dir, paste0("tabela_", tabela_num, "_", var_str, ".tex"))
  
  df_fmt <- df %>%
    mutate(across(where(is.numeric), ~ formatC(., format = "f", digits = 4, decimal.mark = ",")))
  
  # Se caption não for vazio, combina com o título explicativo
  caption_final <- if (caption != "") {
    paste(caption, "-", titulo)
  } else {
    titulo
  }
  
  latex_code <- knitr::kable(df_fmt, format = "latex", booktabs = TRUE,
                             caption = caption_final, align = "c") %>%
    kableExtra::kable_styling(latex_options = "HOLD_position")
  
  writeLines(latex_code, file_name)
  
  cat("📂 Tabela exportada para:", file_name, "\n\n")
  cat("<button onclick=\"this.nextElementSibling.style.display=this.nextElementSibling.style.display==='none'?'block':'none'\">Mostrar/ocultar LaTeX</button>\n")
  cat("<pre style='display:none'><code>")
  cat(latex_code)
  cat("</code></pre>\n")
}

# --------------------------------------------------------------
# Exportar tabelas (Parte III)
# --------------------------------------------------------------
exportar_tabela_latex_p2 <- function(df, tabela_num, var_str = NULL, titulo = "", caption = "") {
  if (!is.data.frame(df)) {
    message("⚠️ Objeto não é data.frame, ignorado em exportar_tabela_latex_p2")
    return(NULL)
  }
  
  out_dir <- "latex_p2"
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  
  if (is.null(var_str) || var_str == "") var_str <- "variavel"
  
  file_name <- file.path(out_dir, paste0("tabela_", tabela_num, "_", var_str, ".tex"))
  
  df_fmt <- df %>%
    mutate(across(where(is.numeric),
                  ~ formatC(., format = "f", digits = 4, decimal.mark = ",")))
  
  # Caption final
  caption_final <- if (caption != "") {
    paste(caption, "-", titulo)
  } else {
    titulo
  }
  
  # Gerar LaTeX
  latex_code <- knitr::kable(df_fmt, format = "latex", booktabs = TRUE,
                             caption = caption_final, align = "c") %>%
    kableExtra::kable_styling(latex_options = "HOLD_position")
  
  writeLines(latex_code, file_name)
  
  # Exibir tabela no relatório
  cat("📂 Tabela exportada para:", file_name, "\n\n")
  print(knitr::kable(df_fmt, caption = caption_final, align = "c"))
  
  # Botão HTML com código LaTeX
  cat("<button onclick=\"this.nextElementSibling.style.display=this.nextElementSibling.style.display==='none'?'block':'none'\">Mostrar/ocultar LaTeX</button>\n")
  cat("<pre style='display:none'><code>")
  cat(latex_code)
  cat("</code></pre>\n")
}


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
# Salvar figuras (Parte II)
# --------------------------------------------------------------
salvar_figura_p2 <- function(grafico, nome, titulo, var_str) {
  figura_num <<- figura_num + 1
  
  out_dir <- "figuras_p2"
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  
  file_name <- file.path(out_dir, paste0("figura_", figura_num, "_", var_str, ".jpg"))
  
  # 🔹 Se for ggplot
  if (inherits(grafico, "ggplot")) {
    ggsave(file_name, plot = grafico, width = 7, height = 5, dpi = 300)
    print(grafico)
  } 
  # 🔹 Se for recordedplot (gráficos base, ex: wordcloud)
  else if (inherits(grafico, "recordedplot")) {
    jpeg(file_name, width = 800, height = 600, res = 120)
    replayPlot(grafico)  # redesenha no dispositivo
    dev.off()
    replayPlot(grafico)  # mostra no relatório também
  }
  
  titulo_figura(paste("Figura", figura_num, "-", nome, "-", titulo),
                cor = "darkblue", tamanho = "22px")
  
  cat("📂 Figura exportada para:", file_name, "\n\n")
}


# --------------------------------------------------------------
# Salvar figuras (Parte III)
# --------------------------------------------------------------
salvar_figura_p3 <- function(grafico, nome_figura, titulo, var_str,
                             width = 7, height = 5) {
  figura_num_p3 <<- get0("figura_num_p3", ifnotfound = 0) + 1
  assign("figura_num_p3", figura_num_p3, envir = .GlobalEnv)
  
  out_dir <- "figuras_p3"
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  
  file_name <- file.path(out_dir, paste0("figura", figura_num_p3, "_", var_str, "_", nome_figura, ".jpg"))
  
  if (is.function(grafico)) {
    # grava e também mostra no relatório
    gr <- recordPlot({
      jpeg(file_name, width = width * 100, height = height * 100, res = 120)
      grafico()
      dev.off()
      grafico()
    })
    replayPlot(gr)
    
  } else if (inherits(grafico, "ggplot")) {
    ggsave(file_name, plot = grafico, width = width, height = height, dpi = 300)
    print(grafico)  # exibir no relatório
  }
  
  cat("📂 Figura exportada para:", file_name, "\n\n")
}

