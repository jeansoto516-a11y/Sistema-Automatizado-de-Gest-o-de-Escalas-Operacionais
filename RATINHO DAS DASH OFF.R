## - Code by: JEAN SOTO - jcsbarbosa@paschoalotto.com.br

# =========================
# PACOTES (instale se necessário)
# install.packages(c("openxlsx","dplyr","stringr","lubridate"))
# =========================
library(openxlsx)
library(dplyr)
library(stringr)
library(lubridate)

# =========================
#  CONFIGURAÇÕES GERAIS
# =========================

#  CAMINHO RAIZ DAS ESCALAS (ALTERE SE NECESSÁRIO)
caminho_raiz <- "//10.20.11.22/controlnp1/01. NPI/04. ESCALAS OFF/"

#  NOME PADRÃO DOS ARQUIVOS (ex: ESCALAS_OFF_20250301.xlsx)
filtro_arquivo <- "ESCALAS_OFF"


# =========================
#  PREENCHA AQUI SUAS AÇÕES
# =========================
#  CADA LINHA = UMA AÇÃO
#  VOCÊ PODE ADICIONAR VÁRIAS LINHAS

acoes <- data.frame(
  
  #  TIPO (ex: OP, SUP, etc.)
  TIPO = c("OP"),
  
  # 👉 CPF DO OPERADOR
  CPF = c("123456"),
  
  # 👉 STATUS (ex: ATIVO / INATIVO)
  Status = c("ATIVO"),
  
  # 👉 NOME DO AGENTE (EXATAMENTE COMO NA ESCALA)
  agentName = c("JOAO"),
  
  # 👉 HORÁRIOS
  Login = c("08:00"),
  Logout = c("17:00"),
  Descanso = c("10:00"),
  Almoco = c("12:00"),
  Descanso2 = c("15:00"),
  
  # 👉 DADOS ORGANIZACIONAIS
  CENTRAL = c("SP"),
  SEGMENTO = c("ATENDIMENTO"),
  
  # 👉 PERÍODO QUE A AÇÃO VAI ACONTECER
  DIA_INICIAL = as.Date(c("2025-03-01")),  # DATA INÍCIO
  DATA_FINAL = as.Date(c("2025-03-05")),   # DATA FIM
  
  # 👉 AÇÃO (OBRIGATÓRIO)
  # INCLUIR = adiciona pessoa
  # REMOVER = remove pessoa
  # ALTERAR = altera horários
  SIT = c("INCLUIR")
)

# =========================
# 🔍 FUNÇÃO: EXTRAI DATA DO NOME DO ARQUIVO
# =========================
extrair_data <- function(nome) {
  partes <- str_split(nome, "_")[[1]]
  data_str <- str_remove(partes[length(partes)], ".xlsx")
  
  as.Date(paste(
    substr(data_str,1,4),
    substr(data_str,5,6),
    substr(data_str,7,8),
    sep = "-"
  ))
}

# =========================
# ➕ FUNÇÃO: INCLUIR OPERADOR
# =========================
incluir <- function(df, linha, data_arq) {
  
  # 👉 NÃO DUPLICA CPF
  if ("CPF" %in% names(df)) {
    if (linha$CPF %in% df$CPF) return(df)
  }
  
  nova <- data.frame(
    TIPO = linha$TIPO,
    Data = data_arq,
    CPF = linha$CPF,
    Status = linha$Status,
    agentName = linha$agentName,
    Login = linha$Login,
    Logout = linha$Logout,
    Descanso = linha$Descanso,
    Almoco = linha$Almoco,
    Descanso2 = linha$Descanso2,
    CENTRAL = linha$CENTRAL,
    SEGMENTO = linha$SEGMENTO
  )
  
  bind_rows(df, nova)
}

# =========================
# ❌ FUNÇÃO: REMOVER OPERADOR
# =========================
remover <- function(df, cpf) {
  
  # 👉 REMOVE TODAS AS LINHAS COM ESSE CPF
  if (!"CPF" %in% names(df)) return(df)
  
  df %>% filter(trimws(CPF) != trimws(cpf))
}

# =========================
# 🔄 FUNÇÃO: ALTERAR HORÁRIOS
# =========================
alterar <- function(df, linha) {
  
  # 👉 VALIDA CAMPOS
  if (!all(c("CPF","agentName") %in% names(df))) return(df)
  
  cond <- trimws(df$CPF) == trimws(linha$CPF) &
    toupper(trimws(df$agentName)) == toupper(trimws(linha$agentName))
  
  # 👉 ALTERA SOMENTE HORÁRIOS
  if (any(cond)) {
    df[cond, c("Login","Logout","Descanso","Almoco","Descanso2")] <-
      linha[, c("Login","Logout","Descanso","Almoco","Descanso2")]
  }
  
  df
}

# =========================
# 🚀 EXECUÇÃO PRINCIPAL
# =========================
cat("🚀 Iniciando automação...\n")

for (i in 1:nrow(acoes)) {
  
  # 👉 DEFINE A AÇÃO
  acao <- toupper(trimws(acoes$SIT[i]))
  
  # 👉 IGNORA SE NÃO FOR VÁLIDO
  if (!(acao %in% c("INCLUIR","REMOVER","ALTERAR"))) next
  
  cpf <- acoes$CPF[i]
  data_inicio <- acoes$DIA_INICIAL[i]
  data_fim <- acoes$DATA_FINAL[i]
  
  # 👉 VALIDA DATA
  if (is.na(data_inicio) | is.na(data_fim)) next
  
  # 👉 COMEÇA PELO PRIMEIRO DIA DO MÊS
  data_loop <- floor_date(data_inicio, "month")
  
  while (data_loop <= data_fim) {
    
    # 👉 MONTA CAMINHO: ANO/MÊS
    caminho <- file.path(
      caminho_raiz,
      year(data_loop),
      sprintf("%02d", month(data_loop))
    )
    
    cat("📁 Verificando pasta:", caminho, "\n")
    
    if (dir.exists(caminho)) {
      
      arquivos <- list.files(caminho, full.names = TRUE)
      
      for (arquivo in arquivos) {
        
        # 👉 FILTRA ARQUIVOS CORRETOS
        if (!str_detect(toupper(arquivo), filtro_arquivo)) next
        
        data_arq <- extrair_data(basename(arquivo))
        
        # 👉 IGNORA DOMINGO
        if (wday(data_arq) == 1) next
        
        # 👉 IGNORA FORA DO PERÍODO
        if (data_arq < data_inicio | data_arq > data_fim) next
        
        cat("⚙️ Processando:", arquivo, "\n")
        
        # 👉 ABRE ARQUIVO
        df <- tryCatch({
          read.xlsx(arquivo)
        }, error = function(e) {
          cat("❌ Erro ao abrir arquivo\n")
          return(NULL)
        })
        
        if (is.null(df)) next
        
        linha <- acoes[i, ]
        
        # 👉 EXECUTA AÇÃO
        if (acao == "INCLUIR") df <- incluir(df, linha, data_arq)
        if (acao == "REMOVER") df <- remover(df, cpf)
        if (acao == "ALTERAR") df <- alterar(df, linha)
        
        # 👉 SALVA ARQUIVO
        tryCatch({
          write.xlsx(df, arquivo, overwrite = TRUE)
        }, error = function(e) {
          cat("❌ Erro ao salvar arquivo\n")
        })
      }
      
    } else {
      cat("❌ Pasta não encontrada\n")
    }
    
    # 👉 PRÓXIMO MÊS
    data_loop <- data_loop %m+% months(1)
  }
}
