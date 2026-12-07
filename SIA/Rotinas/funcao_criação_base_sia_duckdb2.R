
#Essa função importa, trata e empilha em duckdb os dbcs do SIA.


#Importação da tabela procedimentos.
procedimentos <- readxl::read_excel(here::here("Bases Gerais", "procedimentos_sus.xlsx") )

#Importação da tabela de municípios
munics <- readxl::read_excel(here::here("Bases Gerais", "munics.xlsx") ) 

#Importação da tabela de ocupações
ocupacao <- readxl::read_excel(here::here("Bases Gerais", "cbo_ocupacao.xlsx") ) 


library(tidyverse)
library(future.apply)
library(data.table)
library(duckdb)

Sys.setenv(LANG = "en")

source(here::here("SIA","Rotinas","funcao_tratar_sia.R"))
source(here::here("SIA","Rotinas","worker_sia.R"))




# Função de importar, empilhar e trata - SIA ------------------------------
importar_empilhar_salvar_sia <- function(
    uf = c("AC","AL","AP","AM","BA","CE","DF","ES","GO",
           "MA","MT","MS","MG","PA","PB","PR","PE","PI",
           "RJ","RN","RS","RO","RR","SC","SP","SE","TO"),
    anos,
    meses = 1:12,
    pasta_dbc,
    pasta_duckdb,
    tabela,
    bloco_tamanho = 6,
    workers = future::availableCores() - 2
) {
  
  if (missing(anos)) stop("Erro: parâmetro `anos` é obrigatório.", call. = FALSE)
  
  
  ufs_todas <- c(
    "AC","AL","AP","AM","BA","CE","DF","ES","GO",
    "MA","MT","MS","MG","PA","PB","PR","PE","PI",
    "RJ","RN","RS","RO","RR","SC","SP","SE","TO"
  )
  
  if (length(uf) == 1 && uf == "ALL") {
    uf <- ufs_todas
  }
  
  
  tictoc::tic()
  
  # ------------------------------------------------------------------
  # Lista arquivos SIA de interesse
  arquivos <- list.files(
    path = pasta_dbc,
    pattern = "\\.dbc$",
    full.names = TRUE
  )
  
  arquivos_sel <- list()
  
  for (u in uf) {
    for (a in anos) {
      ano2 <- sprintf("%02d", a %% 100)
      for (m in meses) {
        mes2 <- sprintf("%02d", m)
        padrao <- paste0("^PA", u, ano2, mes2)
        arquivos_sel <- c(
          arquivos_sel,
          arquivos[grepl(padrao, basename(arquivos))]
        )
      }
    }
  }
  
  arquivos_sel <- unique(arquivos_sel)
  
  if (length(arquivos_sel) == 0) {
    stop("Nenhum arquivo SIA encontrado para os parâmetros informados.", call. = FALSE)
  }
  
  # ------------------------------------------------------------------
  # Divide em blocos
  blocos <- split(
    arquivos_sel,
    ceiling(seq_along(arquivos_sel) / bloco_tamanho)
  )
  
  # ------------------------------------------------------------------
  # Conexão DuckDB (serial)
  con <- DBI::dbConnect(
    duckdb::duckdb(),
    dbdir = pasta_duckdb,
    read_only = FALSE
  )
  
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  
  colunas_tabela <- NULL
  tabela_criada <- FALSE
  
  # ------------------------------------------------------------------
  # Paralelismo
  future::plan(future::multisession, workers = workers)
  on.exit(future::plan(future::sequential), add = TRUE)
  
  # ------------------------------------------------------------------
  # Loop por blocos
  for (i in seq_along(blocos)) {
    
    message("Processando bloco ", i, " de ", length(blocos))
    message("Arquivos no bloco:")
    
    for (arq in blocos[[i]]) {
      message(" - ", basename(arq))
    }
   
    dados_bloco <- future.apply::future_lapply(
      blocos[[i]],
      FUN = worker_sia,
      future.packages = c(
        "read.dbc", "data.table", "dplyr", "stringr", "janitor"
      )
    )
    
    tmp <- data.table::rbindlist(
      dados_bloco,
      use.names = TRUE,
      fill = TRUE
    )
    
    # --------------------------------------------------------------
    # Escrita serial no DuckDB
    if (!tabela_criada) {
      
      DBI::dbWriteTable(
        con,
        name = tabela,
        value = tmp,
        overwrite = TRUE
      )
      
      colunas_tabela <- names(tmp)
      tabela_criada <- TRUE
      
    } else {
      
      novas_colunas <- setdiff(names(tmp), colunas_tabela)
      
      if (length(novas_colunas) > 0) {
        message("Novas colunas detectadas: ", paste(novas_colunas, collapse = ", "))
        for (col in novas_colunas) {
          DBI::dbExecute(
            con,
            sprintf("ALTER TABLE %s ADD COLUMN %s TEXT", tabela, col)
          )
        }
        colunas_tabela <- union(colunas_tabela, novas_colunas)
      }
      
      DBI::dbWriteTable(
        con,
        name = tabela,
        value = tmp,
        append = TRUE
      )
    }
    
    rm(dados_bloco, tmp)
    gc()
  }
  
  beepr::beep()
  tictoc::toc()
}
