#Code by: bdstorres


pacotes <- c("RDCOMClient", "tidyverse", "arrow", "readxl", "data.table", "stringi", "purrr", "httr", "xml2", "lubridate")
lapply(pacotes, require, character.only = TRUE)
rm(pacotes)

init <- as.ITime(Sys.time())



Dir <- data.frame(Escala = "//10.20.11.22/controlnp1/01. NPI/19. Demandas Analistas/01 - Escala WFM/",
                  Escala_off = "//10.20.11.22/misnp1/PA FIXA/0000 - CENTRAIS/RECEPTIVOS/12 - NOVA RECEPTIVOS/01 - HORA HORA/02 - BASES/01 - CAC E CO/06 - ESCALA/",
                  LL = "//10.20.11.22/misnp1/PA FIXA/0000 - CENTRAIS/GERAL/04 - BASES/00 - LOGIN LOGOUT/",
                  LL_C = "//10.20.11.22/misnp1/PA FIXA - RP/01 - CARREFOUR/01 - BASES/02 - STATUS OP/03 - TEMPOS OP/",
                  aux_escala = "//10.20.11.22/misnp1/PA FIXA/0000 - CENTRAIS/GERAL/01 - GERENCIAL/Depara_Escala.xlsx",
                  aux_cdc = "//10.20.11.22/misnp1/PA FIXA/0000 - CENTRAIS/GERAL/01 - GERENCIAL/CDC_Estrutura_Atendimento.xlsx",
                  aux_ger = "//10.20.11.22/misnp1/PA FIXA/0000 - CENTRAIS/GERAL/01 - GERENCIAL/Depara_Gerentes.xlsx",
                  Catraca = "//10.20.11.22/misnp1/PA FIXA/0000 - CENTRAIS/GERAL/99 - YM/02.Passagem_Catraca/",
                  Ponto = "//10.20.11.22/misnp1/PA FIXA/0000 - CENTRAIS/GERAL/99 - YM/01.Marcacao_Ponto/",
                  Folha = "//10.20.11.22/misnp1/PA FIXA/0000 - CENTRAIS/GERAL/04 - BASES/09 - FOLHA ATIVOS/",
                  Atestado = "//10.20.11.22/misnp1/PA FIXA/0000 - CENTRAIS/GERAL/04 - BASES/18 - ATESTADOS/",
                  Ferias = "//10.20.11.22/misnp1/PA FIXA/0000 - CENTRAIS/GERAL/04 - BASES/19 - PRAZO FATAL/",
                  Infra = "//10.20.11.22/misnp1/PA FIXA/0000 - CENTRAIS/GERAL/02 - INFRA/INFRA_UNIFICADA.xlsx",
                  Infra_Carrefour = "//10.20.11.22/misnp1/PA FIXA - RP/01 - CARREFOUR/00 - INFRA/INFRA_UNIFICADA_CARREFOUR.xlsx",
                  Infra_Honda = "//10.20.11.22/misnp1/PA FIXA - RP/02 - HONDA/00 - INFRA/INFRA_UNIFICADA.xlsx",
                  Infra_Unicatolica = "//10.20.11.22/misnp1/PA FIXA - RP/03 - UNIVERSIDADE CATOLICA/00 - INFRA/INFRA_UNIFICADA.xlsx",
                  Justificativa = "//10.20.11.22/misnp1/PA FIXA/0000 - CENTRAIS/GERAL/04 - BASES/08 - ABS GERENCIAL/aux_justificativa.xlsx",
                  Folga = "//10.20.11.22/misnp1/PA FIXA/0000 - CENTRAIS/GERAL/04 - BASES/08 - ABS GERENCIAL/00 - ABS ATENDIMENTO/0 - Justificativa/",
                  Destino = "//10.20.11.22/misnp1/PA FIXA/0000 - CENTRAIS/GERAL/04 - BASES/08 - ABS GERENCIAL/00 - ABS ATENDIMENTO/",
                  Dest_Report = "//10.20.11.22/misnp1/PA FIXA/0000 - CENTRAIS/GERAL/04 - BASES/08 - ABS GERENCIAL/00 - ABS ATENDIMENTO/1 - Report Escala/")

for (i in 1) {
  
  dt.base <- Sys.Date()-i
  anomes <- format(dt.base, "%Y%m")
  mes_ext <- toupper(format(dt.base, "%B"))
  anomesdia <- format(dt.base, "%Y%m%d")
  pri.dt <- floor_date(dt.base, "month")
  ult.dt <- ceiling_date(dt.base, "month")-1
  
  
  
  #### .: funcoes :. ####  
  
  fix_date <- function(x){
    x <- as.character(x)
    out <- as.Date(rep(NA_character_, length(x)))
    
    ok <- !is.na(x) & x != ""
    if(!any(ok)) return(out)
    
    y <- x[ok]
    y <- trimws(y)
    
    is_xl <- nchar(y) == 5 & !grepl("[^0-9]", y)
    is_br <- nchar(y) == 10 & substr(y, 3, 3) == "/" & substr(y, 6, 6) == "/"
    is_eg <- nchar(y) == 10 & substr(y, 5, 5) == "/" & substr(y, 8, 8) == "/"
    
    idx <- which(ok)
    if(any(is_xl)) out[idx[is_xl]] <- as.Date(as.integer(y[is_xl]), origin="1899-12-30")
    if(any(is_br)) out[idx[is_br]] <- as.Date(y[is_br], "%d/%m/%Y")
    if(any(is_eg)) out[idx[is_eg]] <- as.Date(y[is_eg])
    
    out
  }
  
  #### .: OBTENCAO DAS BASES :. ####
  
  # Gerando bases vazias -- bases possuem varios dias
  
  BD.ESCALA <- data.frame()
  BD.ESCALA2 <- data.frame()
  BD.LOG <- data.frame()
  BD.LOG.C <- data.frame()
  BD.CATRACA <- data.frame()
  BD.PONTO <- data.frame()
  BD.ATIVOS <- data.frame()
  BD.DESLIGADOS <- data.frame()
  BD.FERIAS <- data.frame()
  BD.FOLGA <- data.frame()
  
  #### .: LISTANDO ARQUIVOS :. ####
  
  ls.escala <- list.files(Dir$Escala, full.names = T, recursive = T, pattern = anomes)
  ls.escala <- ls.escala[!grepl("^~\\$", basename(ls.escala))]
  ls.escala_off <- list.files(Dir$Escala_off, full.names = T, recursive = T, pattern = anomes)
  ls.escala_off <- ls.escala_off[!grepl("^~\\$", basename(ls.escala_off))]
  ls.log <- list.files(Dir$LL, full.names = T, recursive = T)
  ls.log <- ls.log[grepl(anomes, ls.log)]
  ls.log <- ls.log[!grepl("^~\\$", basename(ls.log))]
  ls.log.c <- list.files(Dir$LL_C, full.names = T, recursive = T)
  ls.log.c <- ls.log.c[grepl(mes_ext, toupper(ls.log.c))]
  ls.catraca <- list.files(Dir$Catraca, full.names = T, recursive = T, pattern = anomes)
  ls.catraca <- ls.catraca[!grepl("^~\\$", basename(ls.catraca))]
  ls.ponto <- list.files(Dir$Ponto, full.names = T, pattern = "\\.parquet$", recursive = T)
  ls.ponto <- ls.ponto[grepl(anomes, ls.ponto)]
  ls.folha <- list.files(Dir$Folha, full.names = T, recursive = T, pattern = anomes)
  ls.ativo <- ls.folha[grepl("ativo", ls.folha)]
  ls.desligado <- ls.folha[grepl("desligado", ls.folha)]
  ls.atestado <- list.files(Dir$Atestado, full.names = T, recursive = F, pattern = "atest")
  ls.punicoes <- list.files(Dir$Atestado, full.names = T, recursive = T, pattern = "puni")
  ls.ferias <- tail(list.files(Dir$Ferias, full.names = T, recursive = F, pattern = "Fatal"), 1)
  ls.folga <- list.files(Dir$Folga, full.names = T, pattern = "\\.xlsx$")
  
  #### .: CONSOLIDANDO ARQUIVOS :. ####
  
  for (arq in ls.escala) {
    x <- read_excel(arq, col_types = "text")
    colnames(x) <- stri_trans_general(colnames(x), "Latin-ASCII")
    BD.ESCALA <- bind_rows(BD.ESCALA, x)
    cat("\n", basename(arq))
  }
  
  for (arq in ls.escala_off) {
    x <- read_excel(arq, col_types = "text")
    colnames(x) <- stri_trans_general(colnames(x), "Latin-ASCII")
    
    nm <- stringr::str_replace(basename(arq), "^(.+?)_\\d{8}\\.(xlsx|xlsm|xls|xlsb|csv)$", "\\1")
    
    x <- x %>% 
      dplyr::mutate(Data = as.Date(str_extract(basename(arq), "\\d{8}"), "%Y%m%d"))
    
    if(length(x) > 6 & c("tvID") %in% colnames(x)){
      x <- x %>% 
        dplyr::transmute(Data = Data, NC = tvID, CENTRAL = ifelse(CENTRAL == "WHATSAPP", "TRANSBORDO_WHATSAPP", 
                                                                  ifelse(CENTRAL == "TRANSBORDO_WHATSAPP", "WHATSAPP_VOZ",
                                                                         ifelse(CENTRAL == "WHATSAPP_IU_PERSON", "CB_WHATSAPP_IU_PERSON", CENTRAL))))
    } else {
      x <- x %>% 
        dplyr::transmute(Data = Data, NC = NC, CENTRAL = nm)
    }
    
    BD.ESCALA2 <- bind_rows(BD.ESCALA2, x)
    cat("\n", basename(arq))
  }
  
  for (arq in ls.catraca) {
    x <- read_parquet(arq)
    colnames(x) <- stri_trans_general(colnames(x), "Latin-ASCII")
    BD.CATRACA <- bind_rows(BD.CATRACA, x)
    cat("\n", basename(arq))
  }
  
  for (arq in ls.folga) {
    x <- read_excel(arq, col_types = "text")
    colnames(x) <- stri_trans_general(colnames(x), "Latin-ASCII")
    BD.FOLGA <- bind_rows(BD.FOLGA, x)
    cat("\n", basename(arq))
  }
  
  for (arq in ls.log.c) {
    x <- arrow::read_parquet(arq)
    colnames(x) <- stri_trans_general(colnames(x), "Latin-ASCII")
    BD.LOG.C <- bind_rows(BD.LOG.C, x)
    cat("\n", basename(arq))
  }
  
  BD.PONTO <- open_dataset(ls.ponto) %>%
    collect()
  
  for (arq in ls.ativo) {
    if(!str_detect(arq, "~") & !str_detect(arq, ".parquet")){  
      x <- openxlsx::read.xlsx(arq, colNames = TRUE)
      colnames(x) <- gsub("^<!\\[CDATA\\[|\\]\\]>$", "", stri_trans_general(colnames(x), "Latin-ASCII"))
      colnames(x)[1] <- c("COD.EMPRESA")
      
      x <- x %>% dplyr::mutate_at(vars(everything()), ~ gsub("^<!\\[CDATA\\[|\\]\\]>$", "", .)) %>% 
        dplyr::mutate_at(vars(everything()), ~ stri_trans_general(., "Latin-ASCII")) %>% 
        dplyr::mutate(Data = as.Date(str_extract(basename(arq), "\\d{8}"), "%Y%m%d"),
                      DATA.ADMISSAO = as.Date(as.numeric(DATA.ADMISSAO), origin = "1899-12-30")) %>%
        dplyr::filter(DATA.ADMISSAO <= Data) %>% 
        dplyr::select(Data, everything())
      
      BD.ATIVOS <- bind_rows(BD.ATIVOS, x)
      cat("\n", basename(arq))
    }
  }
  
  BD_INFRA_ITAU <- read_excel(Dir$Infra, col_types = "text", sheet = "INFRA_GERAL") %>% 
    dplyr::filter(SAFRA_INFRA <= anomes) %>% 
    dplyr::arrange(desc(SAFRA_INFRA))
  
  BD_INFRA_ITAU <- BD_INFRA_ITAU %>% 
    dplyr::select(NC_INFRA = NC, CPF_OPERADOR, NOME_OPERADOR, PRODUTO_OPERACAO_OPERADOR, NOME_SUPERVISOR, NOME_COORDENADOR) %>% 
    dplyr::distinct(CPF_OPERADOR, .keep_all = T) %>% 
    dplyr::mutate(CPF_OPERADOR = str_pad(CPF_OPERADOR, 11, "left", 0),
                  NC_INFRA = str_trim(str_pad(NC_INFRA, 6, "left", 0)),
                  NOME_OPERADOR = str_trim(NOME_OPERADOR)) %>% 
    dplyr::mutate_at(vars(everything()), ~ gsub("_", " ", .))
  
  BD_INFRA_C <- read_excel(Dir$Infra_Carrefour, col_types = "text", sheet = 1) %>% 
    dplyr::filter(ANOMES == anomes) %>% 
    dplyr::select(NC_INFRA = Nc, CPF_OPERADOR = Cpf, NOME_OPERADOR = Nome, PRODUTO_OPERACAO_OPERADOR = Skill, NOME_SUPERVISOR = Supervisor, NOME_COORDENADOR = Coordenador) %>% 
    dplyr::distinct(CPF_OPERADOR, .keep_all = T) %>% 
    dplyr::mutate(CPF_OPERADOR = str_pad(CPF_OPERADOR, 11, "left", 0),
                  NC_INFRA = str_trim(str_pad(NC_INFRA, 6, "left", 0)),
                  NOME_OPERADOR = str_trim(NOME_OPERADOR),
                  NOME_COORDENADOR = toupper(NOME_COORDENADOR)) %>% 
    dplyr::mutate_at(vars(everything()), ~ gsub("_", " ", .))
  
  BD_INFRA_H <- read_excel(Dir$Infra_Honda, col_types = "text") %>% 
    dplyr::filter(ANOMES <= anomes) %>% 
    dplyr::select(NC_INFRA = NC, CPF_OPERADOR, NOME_OPERADOR = NOME, PRODUTO_OPERACAO_OPERADOR = SEGMENTO, NOME_SUPERVISOR = SUPERVISAO, NOME_COORDENADOR = GERENTE) %>% 
    dplyr::distinct(CPF_OPERADOR, .keep_all = T) %>% 
    dplyr::mutate(CPF_OPERADOR = str_pad(CPF_OPERADOR, 11, "left", 0),
                  NC_INFRA = str_trim(str_pad(NC_INFRA, 6, "left", 0)),
                  NOME_OPERADOR = str_trim(NOME_OPERADOR),
                  NOME_COORDENADOR = toupper(NOME_COORDENADOR)) %>% 
    dplyr::mutate_at(vars(everything()), ~ gsub("_", " ", .))
  
  BD_INFRA_UNI <- read_excel(Dir$Infra_Unicatolica, col_types = "text") %>% 
    dplyr::filter(ANOMES == anomes) %>% 
    dplyr::select(NC_INFRA = NC, CPF_OPERADOR, NOME_OPERADOR = NOME, PRODUTO_OPERACAO_OPERADOR = SEGMENTO, NOME_SUPERVISOR = SUPERVISAO, NOME_COORDENADOR = GERENTE) %>% 
    dplyr::distinct(CPF_OPERADOR, .keep_all = T) %>% 
    dplyr::mutate(CPF_OPERADOR = str_pad(CPF_OPERADOR, 11, "left", 0),
                  NC_INFRA = str_trim(str_pad(NC_INFRA, 6, "left", 0)),
                  NOME_OPERADOR = str_trim(NOME_OPERADOR),
                  NOME_COORDENADOR = toupper(NOME_COORDENADOR)) %>% 
    dplyr::mutate_at(vars(everything()), ~ gsub("_", " ", .))
  
  BD_INFRA <- bind_rows(BD_INFRA_ITAU, BD_INFRA_C, BD_INFRA_H, BD_INFRA_UNI) %>% 
    dplyr::distinct(CPF_OPERADOR, .keep_all = T)
  
  BD.ATIVOS.ok <- BD.ATIVOS %>% 
    dplyr::arrange(desc(INICIO.AFASTAMENTO)) %>% 
    dplyr::distinct(MATRICULA, .keep_all = T)
  
  BD.DESLIGADOS <- openxlsx::read.xlsx(tail(ls.desligado, 1), colNames = TRUE)
  colnames(BD.DESLIGADOS) <- gsub("^<!\\[CDATA\\[|\\]\\]>$", "", stri_trans_general(toupper(colnames(BD.DESLIGADOS)), "Latin-ASCII"))
  colnames(BD.DESLIGADOS)[1] <- c("COD.EMPRESA")
  
  BD.DESLIGADOS <- BD.DESLIGADOS %>% 
    dplyr::mutate_at(vars(everything()), ~ gsub("^<!\\[CDATA\\[|\\]\\]>$", "", .))
  
  BD.FERIAS <- openxlsx::read.xlsx(ls.ferias, colNames = TRUE)
  colnames(BD.FERIAS) <- gsub("^<!\\[CDATA\\[|\\]\\]>$", "", stri_trans_general(toupper(colnames(BD.FERIAS)), "Latin-ASCII"))
  
  OP.FERIAS <- BD.FERIAS %>% 
    dplyr::mutate_at(vars(everything()), ~ gsub("^<!\\[CDATA\\[|\\]\\]>$", "", .)) %>% 
    dplyr::filter(INICIO.FERIAS.PROGRAMADAS != "00/00/0000") %>% 
    dplyr::mutate(INICIO_FERIAS = as.Date(as.numeric(INICIO.FERIAS.PROGRAMADAS), origin = "1899-12-30"),
                  DIAS_FERIAS = as.numeric(DIAS.DE.FERIAS.PROGRAMADAS),
                  FIM_FERIAS = as.Date(INICIO_FERIAS + DIAS_FERIAS),
                  NC = str_pad(CADASTRO, 6, "left", 0)) %>% 
    dplyr::filter(FIM_FERIAS >= pri.dt & INICIO_FERIAS <= ult.dt) %>% 
    dplyr::select(NC, INICIO_FERIAS, FIM_FERIAS) %>% 
    dplyr::arrange(desc(INICIO_FERIAS)) %>% 
    dplyr::distinct(NC, .keep_all = T)
  
  BD.LOG <- read_excel(ls.log, col_types = "text") %>% 
    dplyr::transmute(Key = paste0(as.Date(DATAS, "%d/%m/%Y"), str_pad(CPF, 11, "left", 0)),
                     LOG = 1) %>% 
    dplyr::distinct()
  
  BD.LOGC <- BD.LOG.C %>% 
    dplyr::filter(Logado != "0") %>% 
    dplyr::transmute(Chave = paste0(as.Date(Data), str_pad(NC, 6, "left", 0)),
                     LOG_C = 1)
  
  BD_JUSTIFICATIVA <- read_excel(Dir$Justificativa, col_types = "text") %>% 
    dplyr::transmute(Key = paste0(as.Date(as.numeric(DATA), origin = "1899-12-30"), CPF), `JUSTIFICATIVA ABS`) %>% 
    dplyr::distinct()
  
  #### .: TRATAMENTO E PREPARACAO DAS BASES :. ####
  
  INFO_ATIVO <- BD.ATIVOS.ok %>% 
    dplyr::select(NC = MATRICULA, CPF, Nome = NOME.COLABORADOR, Admissao = DATA.ADMISSAO, Nascimento = DATA.DE.NASCIMENTO, Rescisao = RESCISAO.PROGRAMADA, Predio = NOME.FILIAL, CDC = NOME.CCUSTO,
                  SUPERVISOR = LIDER.IMEDIATO, GERENTE = LIDER.SUPERIOR, Ausencia = SITUACAO, Inicio_aus = INICIO.AFASTAMENTO, Fim_aus = FIM.AFASTAMENTO) %>% 
    dplyr::mutate_at(vars(Admissao, Nascimento, Inicio_aus, Fim_aus, Rescisao), ~ as.Date(as.numeric(.), origin = "1899-12-30")) %>% 
    dplyr::mutate(STATUS_OP = "ATIVO") %>% 
    dplyr::mutate_at(vars(everything()), ~ stri_trans_general(., "Latin-ASCII"))
  
  SUPERVISORES <- unique(INFO_ATIVO$SUPERVISOR)
  
  DEPARA_GERENCIA <- read_excel(Dir$aux_ger)
  
  INFO_DESLIGADO <- BD.DESLIGADOS %>% 
    dplyr::filter(CAUSA.DEMISSAO != "Transferencia p/ Outra Empresa") %>% 
    dplyr::select(NC = MATRICULA, CPF, Nome = NOME.COLABORADOR, Admissao = DATA.ADMISSAO, Rescisao = RESCISAO.PROGRAMADA, Predio = NOME.FILIAL, CDC = NOME.CCUSTO) %>% 
    dplyr::mutate_at(vars(Admissao, Rescisao), ~ as.Date(as.numeric(.), origin = "1899-12-30")) %>% 
    dplyr::mutate(STATUS_OP = "DESLIGADO") %>% 
    dplyr::mutate_at(vars(everything()), ~ stri_trans_general(., "Latin-ASCII"))
  
  INFO_STATUS <- bind_rows(INFO_ATIVO, INFO_DESLIGADO) %>% 
    dplyr::mutate(NC = str_pad(NC, 6, "left", 0),
                  CPF = gsub("[^0-9]", "", CPF)) %>%
    dplyr::arrange(desc(Rescisao)) %>% 
    dplyr::distinct(NC, .keep_all = T)
  
  INFO2 <- INFO_STATUS %>% 
    dplyr::arrange(desc(Admissao)) %>% 
    dplyr::distinct(Nome, .keep_all = T) %>% 
    dplyr::select(Nome, NC)
  
  INFO3 <- INFO2 %>% dplyr::select(NC) %>% dplyr::mutate(NC2 = NC)
  
  atv_temp <- INFO_STATUS %>% dplyr::select(NC, CPF)
  atv_temp2 <- INFO_STATUS %>% dplyr::select(NC, NOME_CI = Nome)
  
  infra_temp <- BD_INFRA %>% dplyr::select(CPF = CPF_OPERADOR, CENTRAL_OP = PRODUTO_OPERACAO_OPERADOR, NOME = NOME_OPERADOR)
  
  # NCs <- unique(BD.ESCALA.ok$NC)
  
  BD.ESCALA <- BD.ESCALA %>% dplyr::mutate_at(vars(everything()), ~ as.character(.))
  BD.ESCALA2 <- BD.ESCALA2 %>% dplyr::mutate_at(vars(everything()), ~ as.character(.))
  
  BD.ESCALA2.ok <- bind_rows(BD.ESCALA, BD.ESCALA2) %>% 
    dplyr::mutate(NC = str_pad(NC, 6, "left", 0)) %>% 
    # dplyr::filter(!NC %in% NCs) %>% 
    dplyr::left_join(atv_temp, "NC") %>% 
    dplyr::left_join(infra_temp, "CPF") %>%
    dplyr::mutate(CENTRAL = gsub(" ", "_",ifelse(CENTRAL %in% c("CARREFOUR", "ATENDHONDA", "FCATOLICA"), CENTRAL_OP, CENTRAL))) %>%
    dplyr::filter(!is.na(CENTRAL)) %>% 
    dplyr::select(Data, NC, Nome = NOME, CENTRAL)
  
  sum(is.na(BD.ESCALA2.ok$CENTRAL))
  nrow(BD.ESCALA2.ok)
  
  OP.ESCALA <- BD.ESCALA2.ok %>% 
    dplyr::distinct(Data, NC, .keep_all = T) %>%
    dplyr::filter(!is.na(NC)) %>% 
    dplyr::mutate(NC = str_trim(NC),
                  Chave = paste0(Data, NC))
  
  NC_ESCALA <- unique(OP.ESCALA$NC)
  
  #### .: TRATANDO ATESTADO E PUNICAO :. ####
  
  BD.PUNICAO <- data.frame()
  
  for(arq in ls.punicoes){
    
    x <- read_excel(arq, col_types = "text", sheet = "PUNICOES")
    
    colnames(x) <- stri_trans_general(colnames(x), "Latin-ASCII")
    
    BD.PUNICAO <- bind_rows(BD.PUNICAO, x)
    cat("\n", basename(arq))
  }
  
  
  BD.PUNICAO <- BD.PUNICAO %>% 
    dplyr::mutate_at(vars(everything()), ~ stri_trans_general(., "Latin-ASCII")) %>% 
    dplyr::mutate_at(vars(`DATA DA OCORRENCIA`, DE, ATE), ~ as.Date(as.numeric(.), origin = "1899-12-30"))
  
  BD.ATESTADO <- data.frame()
  
  for(arq in ls.atestado){
    x <- read_excel(arq, col_types = "text", sheet = "ATESTADOS") %>% 
      dplyr::mutate_at(vars(everything()), ~ stri_trans_general(., "Latin-ASCII"))
    
    colnames(x) <- str_trim(stri_trans_general(colnames(x), "Latin-ASCII"))
    
    BD.ATESTADO <- bind_rows(BD.ATESTADO, x)
    cat("\n", basename(arq))
  }
  
  OP.ATESTADO <- BD.ATESTADO %>% 
    dplyr::mutate_at(vars(INICIO, FIM), ~ fix_date(.)) %>% 
    dplyr::mutate_at(vars(`HORA INICIO`, `HORA FIM`), ~ as.ITime(.)) %>% 
    dplyr::mutate(NC = str_pad(NC, 6, "left", 0),
                  JUSTIFICATIVA = ifelse(str_detect(SITUACAO, "Atestado"), "ATESTADO",
                                         ifelse(str_detect(SITUACAO, "Licenca"), "LICENCA", "ATESTADO"))) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      DATA_SEQ = {
        ini <- dplyr::coalesce(INICIO, FIM)
        fim <- dplyr::coalesce(FIM, INICIO)
        if (is.na(ini) || is.na(fim)) {
          list(as.Date(NA))
        } else {
          if (fim < ini) { tmp <- ini; ini <- fim; fim <- tmp }
          list(seq(ini, fim, by = "day"))
        }
      }) %>%
    dplyr::ungroup() %>%
    tidyr::unnest(DATA_SEQ) %>%
    dplyr::arrange(NC, DATA_SEQ) %>% 
    dplyr::transmute(Chave = paste0(DATA_SEQ, NC) , JUSTIFICATIVA, DETALHE_ABS = SITUACAO) %>% 
    dplyr::distinct(Chave, .keep_all = T)
  
  
  OP.PUNICAO <- BD.PUNICAO %>% 
    dplyr::filter(!is.na(DE)) %>% 
    dplyr::mutate(NC = str_pad(NC, 6, "left", 0))%>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      DATA_SEQ = {
        ini <- dplyr::coalesce(DE, ATE)
        fim <- dplyr::coalesce(ATE, DE)
        if (is.na(ini) || is.na(fim)) {
          list(as.Date(NA))
        } else {
          if (fim < ini) { tmp <- ini; ini <- fim; fim <- tmp }
          list(seq(ini, fim, by = "day"))
        }
      }) %>%
    dplyr::ungroup() %>%
    tidyr::unnest(DATA_SEQ) %>%
    dplyr::arrange(NC, DATA_SEQ) %>% 
    dplyr::transmute(Chave = paste0(DATA_SEQ, NC), PUNICAO, DETALHE_PUNICAO = `MOTIVO DA PUNICAO`)%>% 
    dplyr::distinct(Chave, .keep_all = T)
  
  OP.FOLGA <- BD.FOLGA %>% 
    dplyr::transmute(Chave = paste0(as.Date(as.numeric(Data), origin = "1899-12-30"), str_pad(NC, 6, "left", 0)),
                     Status = Status) %>% 
    dplyr::filter(Status %in% c("FOLGA", "FERIAS"))
  
  OP.CATRACA <- BD.CATRACA %>% 
    dplyr::transmute(Chave = paste0(as.Date(Data, "%d/%m/%Y"), str_pad(Matricula, 6, "left", 0)),
                     ACESSO_C = 1) %>% 
    dplyr::distinct(Chave, .keep_all = T)
  
  OP.PONTO <- BD.PONTO %>% 
    dplyr::transmute(Chave = paste0(Data, NC),
                     ACESSO_P = 1) %>% 
    dplyr::distinct(Chave, .keep_all = T)
  
  #### .: SECAO PROPRIA PRA TRATAR OS OPERADORES NA LISTA DA ESCALA :. ####
  
  ALT.INFRA <- BD_INFRA %>% 
    dplyr::select(NC_INFRA, CPF_OPERADOR) %>% 
    dplyr::distinct(NC_INFRA, .keep_all = T)
  
  ALT.INFRA2 <- BD_INFRA %>% 
    dplyr::select(NOME_OPERADOR, CPF_OPERADOR2 = CPF_OPERADOR) %>% 
    dplyr::distinct(NOME_OPERADOR, .keep_all = T)
  
  ALT.INFO <- INFO_STATUS %>% 
    dplyr::arrange(desc(Admissao)) %>% 
    dplyr::select(NC, CPF) %>% 
    dplyr::distinct(NC, .keep_all = T)
  
  ALT.INFO2 <- INFO_STATUS %>% 
    dplyr::arrange(desc(Admissao)) %>% 
    dplyr::select(CPF, NC)%>% 
    dplyr::distinct(CPF, .keep_all = T)
  
  ESCALA.OP.OK <- OP.ESCALA %>% 
    dplyr::left_join(ALT.INFRA, c("NC" = "NC_INFRA")) %>% 
    dplyr::left_join(ALT.INFO, "NC") %>% 
    dplyr::left_join(ALT.INFRA2, c("Nome" = "NOME_OPERADOR")) %>% 
    dplyr::mutate(CPF = ifelse(is.na(CPF) & NC != "202507", CPF_OPERADOR, CPF),
                  CPF = ifelse(is.na(CPF), CPF_OPERADOR2, CPF),
                  CPF = str_pad(CPF, 11, "left", 0)) %>% 
    dplyr::select(-CPF_OPERADOR, -CPF_OPERADOR2) %>% 
    dplyr::left_join(ALT.INFO2, "CPF") %>% 
    dplyr::arrange(desc(NC.x)) %>% 
    dplyr::distinct(Data, CPF, NC.y, .keep_all = T) %>% 
    dplyr::select(Data, NC = NC.y, Nome, CENTRAL, CPF_nc = CPF) %>% 
    dplyr::mutate(Chave = paste0(Data, str_pad(NC, 6, "left", 0)),
                  Key = paste0(Data, CPF_nc))
  
  info <- INFO_STATUS %>% dplyr::select(-Nome, -CDC)
  
  info_cdc <- BD.ATIVOS %>% 
    dplyr::transmute(Chave = paste0(Data, str_pad(MATRICULA, 6, "left", 0)), CDC = NOME.CCUSTO) %>% 
    dplyr::distinct()
  
  #### .: TABELAS ABS :. ####
  
  TABELA_ABS <- ESCALA.OP.OK %>% 
    dplyr::filter(Data <= dt.base) %>% 
    dplyr::left_join(info, "NC") %>%
    dplyr::left_join(info_cdc, "Chave") %>% 
    dplyr::group_by(NC) %>% tidyr::fill(CDC) %>% dplyr::ungroup() %>% 
    dplyr::left_join(BD_INFRA, c("CPF_nc" = "CPF_OPERADOR")) %>%
    dplyr::left_join(OP.FERIAS, "NC") %>% 
    dplyr::left_join(BD.LOG, "Key") %>% 
    dplyr::left_join(BD.LOGC, "Chave") %>% 
    dplyr::left_join(OP.CATRACA, "Chave") %>%
    dplyr::left_join(OP.PONTO, "Chave") %>%
    dplyr::left_join(OP.ATESTADO, "Chave") %>% 
    dplyr::left_join(OP.PUNICAO, "Chave") %>% 
    dplyr::left_join(OP.FOLGA, "Chave") %>% 
    dplyr::left_join(atv_temp2, "NC") %>% 
    dplyr::mutate(SUPERVISOR = ifelse(NOME_SUPERVISOR == "" | is.na(NOME_SUPERVISOR), SUPERVISOR, NOME_SUPERVISOR),
                  GERENTE = ifelse(NOME_COORDENADOR == "" | is.na(NOME_COORDENADOR), GERENTE, NOME_COORDENADOR),
                  Nome = coalesce(Nome, NOME_OPERADOR, NOME_CI),
                  Diames = format(as.Date(Data), "%d/%m"),
                  Niver = format(as.Date(Nascimento), "%d/%m"),
                  CENTRAL = gsub(" ", "_", str_trim(CENTRAL)),
                  CENTRAL = ifelse(CENTRAL == "CAMBIO PERSON", "CAMBIO PF PERSONNALITE NP", CENTRAL)) %>%
    dplyr::select(-NC_INFRA, -NOME_OPERADOR, -NOME_SUPERVISOR, -NOME_COORDENADOR) %>% 
    dplyr::left_join(DEPARA_GERENCIA, "GERENTE") %>% 
    dplyr::mutate(LOG = ifelse(is.na(LOG), LOG_C, LOG),
                  STATUS_OPERADOR = ifelse(coalesce(Ausencia == "FERIAS", FALSE) & (Data >= Inicio_aus & Data <= Fim_aus), "FERIAS",
                                           ifelse(coalesce(!is.na(Rescisao), FALSE) & Data > Rescisao, "DESLIGADO", "ATIVO")),
                  ABS = ifelse(is.na(LOG) & is.na(ACESSO_C) & is.na(ACESSO_P), 0, 1),
                  JUSTIFICATIVA_ABS = ifelse(!is.na(JUSTIFICATIVA) & ABS == 0, JUSTIFICATIVA,
                                             ifelse(Diames == Niver, "FOLGA",
                                                    ifelse(ABS == 0 & STATUS_OPERADOR == "ATIVO" & !is.na(PUNICAO), "SUSPENSAO", 
                                                           ifelse(ABS == 0 & STATUS_OPERADOR == "ATIVO", "INJUSTIFICADO",NA)))),
                  JUSTIFICATIVA_ABS = ifelse(STATUS_OPERADOR != "ATIVO", STATUS_OPERADOR, JUSTIFICATIVA_ABS)) %>% 
    dplyr::left_join(BD_JUSTIFICATIVA, "Key") %>%
    dplyr::mutate(JUSTIFICATIVA_REAL = ifelse(coalesce(JUSTIFICATIVA_ABS, "") == "INJUSTIFICADO" & coalesce(`JUSTIFICATIVA ABS`, "") %in% c("FOLGA", "REMANEJADO", "LICENCA"), `JUSTIFICATIVA ABS`, JUSTIFICATIVA_ABS),
                  JUSTIFICATIVA_REAL = ifelse(coalesce(Status, "") == "FOLGA" & coalesce(JUSTIFICATIVA_REAL, "") == "INJUSTIFICADO", Status, JUSTIFICATIVA_REAL),
                  SUPERVISOR = ifelse(CENTRAL == "INTERVENCAO_CARTOES", "CAMILA RIBEIRO FELIX LEANDRO", toupper(str_trim(SUPERVISOR)))) %>% 
    dplyr::select(Data, NC, CPF = CPF_nc, Status = STATUS_OPERADOR, Nome, CDC, Central = CENTRAL, Supervisor = SUPERVISOR, Gerente = GERENTE, Head = GERENTE_EX,
                  Logou = LOG, Acesso = ACESSO_C, Ponto = ACESSO_P, Atestado = JUSTIFICATIVA, `Detalhe Atestado` = DETALHE_ABS, Punicao = PUNICAO, `Detalhe Punicao` = DETALHE_PUNICAO,
                  JUSTIFICATIVA = JUSTIFICATIVA_REAL) %>% 
    dplyr::filter(!is.na(NC))
  
  info2 <- info %>% 
    dplyr::select(NC, STATUS_OP)
  
  depara_cdc <- read_excel(Dir$aux_cdc, col_types = "text") %>% 
    dplyr::select(CDC = 1, 4) %>% 
    dplyr::mutate_at(vars(everything()), ~ stri_trans_general(., "Latin-ASCII"))
  
  depara_escala <- read_excel(Dir$aux_escala, col_types = "text") %>% 
    dplyr::mutate(NOME.ESCALA = str_trim(NOME.ESCALA)) %>% 
    dplyr::distinct(NOME.ESCALA, .keep_all = T)
  
  info_op <- TABELA_ABS %>% 
    dplyr::select(NC, Supervisor2 = Supervisor, Gerente2 = Gerente, Head2 = Head) %>% 
    dplyr::distinct()
  
  CDC <- stri_trans_general(toupper(depara_cdc$CDC), "Latin-ASCII")
  
  colnames(BD.ATIVOS)
  
  TABELA_ABS_CDC <- BD.ATIVOS %>% 
    dplyr::filter(Data <= dt.base & `LIDER.(S/N)` == "N") %>%
    dplyr::filter(!format(Data, "%d/%m") %in% c("01/01", "25/12", "20/11", "16/02", "13/04", "21/04")) %>% 
    dplyr::filter(NOME.CCUSTO %in% CDC) %>% 
    dplyr::select(Data, NC = MATRICULA, CPF, Nome = NOME.COLABORADOR, Admissao = DATA.ADMISSAO, Nascimento = DATA.DE.NASCIMENTO, Rescisao = RESCISAO.PROGRAMADA, Predio = NOME.FILIAL, CDC = NOME.CCUSTO,
                  SUPERVISOR = LIDER.IMEDIATO, GERENTE = LIDER.SUPERIOR, Ausencia = SITUACAO, Inicio_aus = INICIO.AFASTAMENTO, Fim_aus = FIM.AFASTAMENTO, NOME.ESCALA) %>% 
    dplyr::mutate_at(vars(Admissao, Nascimento, Inicio_aus, Fim_aus, Rescisao), ~ as.Date(as.numeric(.), origin = "1899-12-30")) %>% 
    dplyr::left_join(info2, "NC") %>%
    dplyr::mutate(NC = str_pad(NC, 6, "left", 0),
                  CPF = gsub("[^0-9]", "", CPF),
                  Chave = paste0(Data, NC),
                  Key = paste0(Data, CPF),
                  Diames = format(Data, "%d/%m"),
                  Niver = format(Nascimento, "%d/%m"),
                  NOME.ESCALA = str_trim(gsub('^"|"$', '', NOME.ESCALA))) %>% 
    dplyr::mutate_at(vars(everything()), ~ stri_trans_general(., "Latin-ASCII")) %>% 
    dplyr::left_join(DEPARA_GERENCIA, "GERENTE") %>%
    dplyr::left_join(depara_cdc, "CDC") %>% 
    dplyr::left_join(depara_escala, "NOME.ESCALA") %>% 
    dplyr::left_join(OP.CATRACA, "Chave") %>% 
    dplyr::left_join(OP.PONTO, "Chave") %>%
    dplyr::left_join(BD.LOG, "Key") %>% 
    dplyr::left_join(BD.LOGC, "Chave") %>% 
    dplyr::left_join(OP.ATESTADO, "Chave") %>% 
    dplyr::left_join(OP.PUNICAO, "Chave") %>% 
    dplyr::left_join(OP.FOLGA, "Chave") %>% 
    dplyr::mutate(LOG = ifelse(is.na(LOG), LOG_C, LOG),
                  STATUS_OPERADOR = ifelse(coalesce(Ausencia == "FERIAS", FALSE) & (Data >= Inicio_aus & Data <= Fim_aus), "FERIAS",
                                           ifelse(coalesce(!is.na(Rescisao), FALSE) & Data > Rescisao, "DESLIGADO", "ATIVO")),
                  STATUS_OPERADOR = ifelse(is.na(STATUS_OP) | STATUS_OP != "DESLIGADO", STATUS_OPERADOR, STATUS_OP),
                  JUSTIFICATIVA_ABS = ifelse(!is.na(JUSTIFICATIVA) & is.na(LOG) & is.na(ACESSO_C) & is.na(ACESSO_P), JUSTIFICATIVA,
                                             ifelse(Diames == Niver, "FOLGA",
                                                    ifelse(is.na(ACESSO_C) & is.na(LOG) & is.na(ACESSO_P) & STATUS_OPERADOR == "ATIVO" & !is.na(PUNICAO), "SUSPENSAO", 
                                                           ifelse(is.na(ACESSO_C)  & is.na(LOG) & is.na(ACESSO_P) & STATUS_OPERADOR == "ATIVO", "INJUSTIFICADO",NA)))),
                  JUSTIFICATIVA_ABS = ifelse(STATUS_OPERADOR != "ATIVO", STATUS_OPERADOR, JUSTIFICATIVA_ABS),
                  diasem = format(as.Date(Data), "%a"),
                  FILTRO = ifelse(diasem == "sáb" & ATUA_SABADO == "NAO", 0,
                                  ifelse(diasem == "dom" & ATUA_DOMINGO == "NAO", 0, 1)),
                  FILTRO = ifelse(is.na(FILTRO), 0, FILTRO)) %>% 
    dplyr::filter(!GERENTE_EX %in% c("LUIZ GUSTAVO NASCIMENTO", "GUILHERME ROCCO BUSCH", "KAIO FABIO BARBOSA")) %>%
    dplyr::left_join(BD_JUSTIFICATIVA, "Key") %>%
    dplyr::mutate(JUSTIFICATIVA_REAL = ifelse(coalesce(JUSTIFICATIVA_ABS, "") == "INJUSTIFICADO" & coalesce(`JUSTIFICATIVA ABS`, "") %in% c("FOLGA", "REMANEJADO", "LICENCA"), `JUSTIFICATIVA ABS`, JUSTIFICATIVA_ABS),
                  JUSTIFICATIVA_REAL = ifelse(coalesce(Status, "") == "FOLGA" & coalesce(JUSTIFICATIVA_REAL, "") == "INJUSTIFICADO", Status, JUSTIFICATIVA_REAL),
                  Central = NA,
                  SUPERVISOR = ifelse(CDC == "NP - INTERVENCAO", "CAMILA RIBEIRO FELIX LEANDRO", toupper(str_trim(SUPERVISOR)))) %>% 
    dplyr::filter(FILTRO == 1) %>% 
    dplyr::left_join(info_op, "NC") %>%
    dplyr::mutate(SUPERVISOR = ifelse(is.na(SUPERVISOR) | SUPERVISOR == "", Supervisor2, SUPERVISOR),
                  GERENTE = ifelse(is.na(GERENTE) | GERENTE == "", Gerente2, GERENTE),
                  GERENTE_EX = ifelse(is.na(GERENTE_EX), Head2, GERENTE_EX),
                  SEGMENTO = ifelse(SEGMENTO == "" & str_detect(SEGMENTO, "FGC"), "FGC", SEGMENTO)) %>% 
    dplyr::filter(!is.na(GERENTE_EX)) %>% 
    dplyr::select(Data, NC, CPF, Status = STATUS_OPERADOR, Nome, CDC, Central, Supervisor = SUPERVISOR, Gerente = GERENTE, Head = GERENTE_EX,
                  Logou = LOG, Acesso = ACESSO_C, Ponto = ACESSO_P, Atestado = JUSTIFICATIVA, `Detalhe Atestado` = DETALHE_ABS, Punicao = PUNICAO, `Detalhe Punicao` = DETALHE_PUNICAO,
                  JUSTIFICATIVA = JUSTIFICATIVA_REAL, SEGMENTO)
  
  #### .: SALVANDO ARQUIVOS :. ####
  
  TB_ESCALA  <-  TABELA_ABS %>% dplyr::mutate(Anomes = format(as.Date(Data), "%Y%m"))
  TB_CDC  <-  TABELA_ABS_CDC %>% dplyr::mutate(Anomes = format(as.Date(Data), "%Y%m"))
  
  for (anm in unique(TB_ESCALA$Anomes)) {
    ABS <- TB_ESCALA %>% 
      dplyr::filter(Anomes == anm) %>% 
      dplyr::select(-Anomes)
    
    ano <- substr(anm, 1, 4)
    
    Destino <- paste0(Dir$Destino,"ESCALA/",ano,"/")
    
    if(!dir.exists(Destino)){dir.create(Destino, recursive = T)}
    
    setwd(Destino)
    arrow::write_parquet(ABS, paste0(anm,"_ABS_ESCALA.parquet"))
    cat("\nABS Escala salvo:", anm)
  }
  
  for (anm in unique(TB_CDC$Anomes)) {
    ABS <- TB_CDC %>% 
      dplyr::filter(Anomes == anm) %>% 
      dplyr::select(-Anomes)
    
    ano <- substr(anm, 1, 4)
    
    Destino <- paste0(Dir$Destino,"CDC/",ano,"/")
    
    if(!dir.exists(Destino)){dir.create(Destino, recursive = T)}
    
    setwd(Destino)
    arrow::write_parquet(ABS, paste0(anm,"_ABS_CDC.parquet"))
    cat("\nABS Centro de Custo salvo:", anm)
  }
  
  ## GATILHO PARA FLUXO AUTOMATE
  resposta <- POST(
    url = "https://default1de5ae7d2e2549b4b8c0e28ffe5308.0a.environment.api.powerplatform.com:443/powerautomate/automations/direct/workflows/d05e738fb37240138d95ded397ea7d5c/triggers/manual/paths/invoke?api-version=1&sp=%2Ftriggers%2Fmanual%2Frun&sv=1.0&sig=KwDKsPTR1HUN4FGt9XuwhX23TQcHIDsS0wumgUwoEXw",
    body = "ABS",
    encode = "json"
  )
  
  #### .: REPORT CONTROL :. ####
  
  ferias.1 <- INFO_STATUS %>% 
    dplyr::transmute(NC = NC, Ausencia = Ausencia, Inicio_aus = Inicio_aus, Fim_aus = Fim_aus) %>% dplyr::mutate_all(as.character)
  
  ferias.2 <- OP.FERIAS %>% 
    dplyr::transmute(NC = NC, Ausencia = "FERIAS", Inicio_aus = INICIO_FERIAS, Fim_aus = FIM_FERIAS) %>% dplyr::mutate_all(as.character)
  
  ferias <- bind_rows(ferias.1, ferias.2) %>% 
    dplyr::distinct(NC, .keep_all = T)
  
  ctrl_ferias <- TABELA_ABS %>% 
    dplyr::filter(Status == "FERIAS") %>% 
    dplyr::select(Data, NC, CPF, Central, Status) %>% 
    dplyr::left_join(ferias, "NC")
  
  deslig <- BD.DESLIGADOS %>% 
    dplyr::transmute(NC = str_pad(MATRICULA, 6, "left", 0), DESLIGAMENTO = as.Date(as.numeric(`RESCISAO.PROGRAMADA`), origin = "1899-12-30"))
  
  ctrl_desligados <- TABELA_ABS %>% 
    dplyr::filter(Status == "DESLIGADO") %>% 
    dplyr::select(Data, NC, CPF, Central, Status) %>% 
    dplyr::left_join(deslig, "NC")
  
  admiss <- INFO_STATUS %>% 
    dplyr::transmute(NC = NC, Nascimento = Nascimento)
  
  ctrl_folga_an <- TABELA_ABS %>% 
    dplyr::select(Data, NC, CPF, Central, JUSTIFICATIVA) %>% 
    dplyr::left_join(admiss, "NC") %>% 
    dplyr::mutate_at(vars(Data, Nascimento), ~ as.Date(.)) %>% 
    dplyr::mutate(Status = ifelse(format(Data, "%d/%m") == format(Nascimento, "%d/%m"), "Aniversario", NA_character_)) %>% 
    dplyr::filter(!is.na(Status))
  
  setwd(Dir$Dest_Report)
  writexl::write_xlsx(list("FERIAS" = ctrl_ferias, "FOLGA ANIVERSARIO" = ctrl_folga_an, "DESLIGADOS" = ctrl_desligados), paste0(anomes, "_REPORT_ABS.xlsx"))
  
  #### .: ENVIO POR E-MAIL :. ####
  
  fSendEmail <- function(destinatarios, copiados = '', copia_oculta = '', assunto, corpo_email, link_anexo1 = '', link_anexo2 = '', link_anexo3 = '') {
    Outlook <- COMCreate('Outlook.Application') # Abre o Outlook
    Email <- Outlook$CreateItem(0)
    Email[['to']] <- destinatarios # Destinatarios
    Email[['cc']] <- copiados # Copiados
    Email[['bcc']] <- copia_oculta # Copiados ocultos
    Email[['subject']] <- assunto # Assunto
    Email[['HTMLbody']] <- corpo_email # Corpo do email
    if (link_anexo1 != '') Email[['attachments']]$Add(link_anexo1) # Anexo 1
    if (link_anexo2 != '') Email[['attachments']]$Add(link_anexo2) # Anexo 2
    if (link_anexo3 != '') Email[['attachments']]$Add(link_anexo3) # Anexo 3
    Email$Send() # Envia o email
  }
  
  ## Definindo variaveis
  
  mes_upcase <- toupper(format(dt.base, "%b/%y"))
  
  anexo_ctrl <- paste0(Dir$Dest_Report, anomes, "_REPORT_ABS.xlsx")
  
  Saudacao <- ifelse(substr(as.ITime(Sys.time()), 1, 2) < 12, 'Bom dia',
                     ifelse(substr(as.ITime(Sys.time()), 1, 2) < 18, 'Boa tarde', 'Boa noite'))
  
  ## Enviando o e-mail
  
  
  vlddr <- gsub(".vldr", "", basename(list.files(dirname(anexo_ctrl), pattern = ".vldr")))  ## Valida se o arquivo validador existe
  
  if(is_empty(vlddr)){
    setwd(dirname(anexo_ctrl))
    write(NULL, paste0(format(Sys.time()-86400, "%Y-%m-%d"), ".vldr"))  ## Se o arquivo de validar nao existe, ele cria o arquivo com a data de ontem
  }
  
  vlddr <- gsub(".vldr", "", basename(list.files(dirname(anexo_ctrl), pattern = ".vldr")))  ## Pega a data do arquivo validador
  
  if(as.Date(vlddr) != dt.base){
    
    # email <- fSendEmail(
    #   destinatarios = c('plan_atendimento@paschoalotto.com.br', 'atend_planRP@paschoalotto.com.br'),
    #   copiados = c('majrodrigues@paschoalotto.com.br', 'amacdurante@paschoalotto.com.br', 'amcdias@paschoalotto.com.br'),
    #   assunto = paste0('[REPORT ABS] AJUSTE DE STATUS - ESCALA - ', mes_upcase),
    #   corpo_email = paste0(
    #     '<p><span style="color:#808080;">.: E-mail Automatico :.</span></p>',
    #     "<p><b>Prezados, ", Saudacao, "!</b></p>",
    #     "<p>Segue em anexo alguns casos localizados de Status inaderentes dos CI's Escalados no painel do ABS.</p><br>",
    #     '<p><span style="color:#2896D4;">.: Duvidas, comunicar o time de BI:.</span></p>'),
    #   link_anexo1 = anexo_ctrl
    # )
    # 
    if(email){
      setwd(dirname(anexo_ctrl))
      file.remove(list.files(dirname(anexo_ctrl), pattern = ".vldr"))
      write(NULL, paste0(format(Sys.time(), "%Y-%m-%d"), ".vldr"))
    }
  }
  
}

end <- as.ITime(Sys.time())

end - init
