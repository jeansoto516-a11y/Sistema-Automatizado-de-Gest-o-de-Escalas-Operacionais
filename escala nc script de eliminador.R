# sempre alterar o mes seguindo as escalas NC 

ano <- "2026"
mes <- "04"

termo_busca <- ""   # <-- PREENCHA AQUI o NC 


caminho_base <- file.path(
  "E:/PA FIXA/0000 - CENTRAIS/RECEPTIVOS/12 - NOVA RECEPTIVOS/01 - HORA HORA/02 - BASES/01 - CAC E CO/06 - ESCALA",
  ano,
  mes
)

# PACOTES
if (!require(readxl)) install.packages("readxl")
if (!require(tools)) install.packages("tools")
if (!require(writexl)) install.packages("writexl")

library(readxl)
library(tools)
library(writexl)

# LISTAR ARQUIVOS
arquivos <- list.files(
  caminho_base,
  recursive = TRUE,
  full.names = TRUE
)

# FILTRAR: extensão + nome começando com ESCALA
arquivos <- arquivos[
  grepl("\\.xlsx$|\\.xls$|\\.csv$", arquivos, ignore.case = TRUE) &
    grepl("^ESCALA", basename(arquivos), ignore.case = TRUE)
]

# BUSCA COM LINHA 
buscar_em_arquivo <- function(arquivo, termo) {
  
  resultados <- list()
  
  tryCatch({
    
    ext <- tolower(file_ext(arquivo))
    
    if (ext %in% c("xlsx", "xls")) {
      
      abas <- excel_sheets(arquivo)
      
      for (aba in abas) {
        dados <- read_excel(arquivo, sheet = aba, col_names = TRUE)
        
        matriz <- as.matrix(dados)
        match_linhas <- which(apply(matriz, 1, function(linha) {
          any(grepl(termo, linha, ignore.case = TRUE))
        }))
        
        if (length(match_linhas) > 0) {
          for (linha in match_linhas) {
            resultados[[length(resultados) + 1]] <- list(
              arquivo = arquivo,
              aba = aba,
              linha = linha
            )
          }
        }
      }
      
    } else if (ext == "csv") {
      
      dados <- read.csv(arquivo, stringsAsFactors = FALSE)
      
      matriz <- as.matrix(dados)
      match_linhas <- which(apply(matriz, 1, function(linha) {
        any(grepl(termo, linha, ignore.case = TRUE))
      }))
      
      if (length(match_linhas) > 0) {
        for (linha in match_linhas) {
          resultados[[length(resultados) + 1]] <- list(
            arquivo = arquivo,
            aba = NA,
            linha = linha
          )
        }
      }
    }
    
  }, error = function(e) {
    cat("Erro ao ler:", arquivo, "\n")
  })
  
  return(resultados)
}

# EXECUÇÃO
resultado_final <- list()

for (arq in arquivos) {
  res <- buscar_em_arquivo(arq, termo_busca)
  
  if (length(res) > 0) {
    resultado_final <- c(resultado_final, res)
  }
}

# RESULTADO + ESCOLHA
if (length(resultado_final) > 0) {
  
  cat("TERMO ENCONTRADO:\n\n")
  
  for (i in seq_along(resultado_final)) {
    r <- resultado_final[[i]]
    cat(i, "- Arquivo:", r$arquivo,
        if (!is.na(r$aba)) paste("| Aba:", r$aba) else "",
        "| Linha:", r$linha, "\n")
  }
  
  escolha <- as.integer(readline("\nDigite o número do resultado que deseja excluir: "))
  
  if (!is.na(escolha) && escolha >= 1 && escolha <= length(resultado_final)) {
    
    alvo <- resultado_final[[escolha]]
    ext <- tolower(file_ext(alvo$arquivo))
    
    if (ext %in% c("xlsx", "xls")) {
      
      dados <- read_excel(alvo$arquivo, sheet = alvo$aba)
      dados <- dados[-alvo$linha, ]
      
      write_xlsx(dados, alvo$arquivo)
      
    } else if (ext == "csv") {
      
      dados <- read.csv(alvo$arquivo, stringsAsFactors = FALSE)
      dados <- dados[-alvo$linha, ]
      
      write.csv(dados, alvo$arquivo, row.names = FALSE)
    }
    
    cat("Linha removida com sucesso!\n")
    
  } else {
    cat("Escolha inválida.\n")
  }
  
} else {
  cat("Nenhuma ocorrência encontrada para:", termo_busca, "\n")
}