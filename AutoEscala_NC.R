## - Code by: JEAN SOTO - jcsbarbosa@paschoalotto.com.br

##############################################################
# SEMPRE ALTERAR MÊS E ANO NAS VIRADAS OU BUSCAS RETROATIVAS
##############################################################

ano <- "2026"
mes <- "01"

#SEMPRE BUSCAR PELO NC DO OPERADOR
termo_busca <- ""  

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

arquivos <- arquivos[ 
  grepl("\\.xlsx$|\\.xls$|\\.csv$", arquivos, ignore.case = TRUE) &
    grepl("^ESCALA", basename(arquivos), ignore.case = TRUE) #PODEMOS INCLUIR CARREFOUR
]

# FUNÇÃO DE BUSCA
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

# LOOP PRINCIPAL
repeat {
  
  resultado_final <- list()
  
  for (arq in arquivos) {
    res <- buscar_em_arquivo(arq, termo_busca)
    if (length(res) > 0) {
      resultado_final <- c(resultado_final, res)
    }
  }
  
  if (length(resultado_final) == 0) {
    cat("\nNenhuma ocorrência restante para:", termo_busca, "\n")
    break
  }
  
  cat("\nTERMO ENCONTRADO:\n\n")
  
  for (i in seq_along(resultado_final)) {
    r <- resultado_final[[i]]
    cat(i, "- Arquivo:", r$arquivo,
        if (!is.na(r$aba)) paste("| Aba:", r$aba) else "",
        "| Linha:", r$linha, "\n")
  }
  
  #NOVA ENTRADA MULTIPLA
  #SELECIONAR SEMPRE PRIMEIRO NUMERO QUE APARECE NA BUSCA DOS ARQUIVOS
  escolha <- readline("\nDigite os números para excluir (ex: 1;3;5) ou 'sair': ") 
  
  if (tolower(escolha) == "sair") {
    cat("Encerrando...\n")
    break
  }
  
  #SEMPARA MULTIPLAS ESCOLHAS (SEMPRE USAR ";" AO SELECIONAR MAIS DE 1 ARQUIVO)
  escolhas <- as.integer(unlist(strsplit(escolha, ";")))
  escolhas <- escolhas[!is.na(escolhas)]
  
  if (length(escolhas) == 0) {
    cat("Escolha inválida.\n")
    next
  }
  
  # AGRUPAR POR ARQUIVO (EVITA SOBRESCREVER ERRADO)
  selecoes <- resultado_final[escolhas]
  
  agrupado <- split(selecoes, sapply(selecoes, function(x) {
    paste(x$arquivo, x$aba)
  }))
  
  for (grupo in agrupado) {
    
    alvo <- grupo[[1]]
    ext <- tolower(file_ext(alvo$arquivo))
    
    linhas_remover <- sapply(grupo, function(x) x$linha)
    linhas_remover <- sort(unique(linhas_remover), decreasing = TRUE)
    
    if (ext %in% c("xlsx", "xls")) {
      
      dados <- read_excel(alvo$arquivo, sheet = alvo$aba)
      
      for (l in linhas_remover) {
        dados <- dados[-l, ]
      }
      
      write_xlsx(dados, alvo$arquivo)
      
    } else if (ext == "csv") {
      
      dados <- read.csv(alvo$arquivo, stringsAsFactors = FALSE)
      
      for (l in linhas_remover) {
        dados <- dados[-l, ]
      }
      
      write.csv(dados, alvo$arquivo, row.names = FALSE)
    }
    
    cat("Linhas removidas do arquivo:", alvo$arquivo, "\n")
  }
}