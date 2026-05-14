
# sempre alterar o mes seguindo as escalas


ano <- "2026"   # <-- ALTERE AQUI
mes <- "04"     # <-- ALTERE AQUI

# termo de busca sempre buscar pelo NC 
termo_busca <- "125075"   # <-- PREENCHA AQUI O NC 


# CAMINHO de busca 


caminho_base <- file.path(
  "E:/PA FIXA/0000 - CENTRAIS/RECEPTIVOS/12 - NOVA RECEPTIVOS/01 - HORA HORA/02 - BASES/01 - CAC E CO/06 - ESCALA",
  ano,
  mes
)


# PACOTES 

if (!require(readxl)) install.packages("readxl")
if (!require(tools)) install.packages("tools")

library(readxl)
library(tools)

# LISTAR ARQUIVOS

arquivos <- list.files(
  caminho_base,
  recursive = TRUE,
  full.names = TRUE
)

# filtrar Arquivos
arquivos <- arquivos[grepl("\\.xlsx$|\\.xls$|\\.csv$", arquivos, ignore.case = TRUE)]

#  BUSCA

buscar_em_arquivo <- function(arquivo, termo) {
  
  resultados <- list()
  
  tryCatch({
    
    ext <- tolower(file_ext(arquivo))
    
    if (ext %in% c("xlsx", "xls")) {
      
      abas <- excel_sheets(arquivo)
      
      for (aba in abas) {
        dados <- read_excel(arquivo, sheet = aba, col_names = TRUE)
        
        if (any(grepl(termo, as.matrix(dados), ignore.case = TRUE))) {
          resultados[[length(resultados) + 1]] <- paste("Arquivo:", arquivo, "| Aba:", aba)
        }
      }
      
    } else if (ext == "csv") {
      
      dados <- read.csv(arquivo, stringsAsFactors = FALSE)
      
      if (any(grepl(termo, as.matrix(dados), ignore.case = TRUE))) {
        resultados[[1]] <- paste("Arquivo:", arquivo)
      }
    }
    
  }, error = function(e) {
    cat("Erro ao ler:", arquivo, "\n")
  })
  
  return(resultados)
}

# EXECU??O

resultado_final <- list()

for (arq in arquivos) {
  res <- buscar_em_arquivo(arq, termo_busca)
  
  if (length(res) > 0) {
    resultado_final <- c(resultado_final, res)
  }
}

# RESULTADO

if (length(resultado_final) > 0) {
  cat("TERMO ENCONTRADO NOS SEGUINTES LOCAIS:\n\n")
  for (r in resultado_final) {
    cat(r, "\n")
  }
} else {
  cat("Nenhuma ocorr?ncia encontrada para:", termo_busca, "\n")
}