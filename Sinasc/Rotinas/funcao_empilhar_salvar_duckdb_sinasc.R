library(tidyverse)
library(data.table)
library(read.dbc)
library(duckdb)

#' Importa, empilha e salva microdados DBC do SINASC em formato DuckDB
#'
#' @param uf Vetor de UFs. "BR" importa somente o Brasil consolidado.
#'           "ALL" importa todas as UFs, exceto BR e EX.
#' @param ano Vetor de anos de interesse.
#' @param origem_dir Pasta de origem dos arquivos DBC.
#' @param destino_dir Pasta de destino do arquivo DuckDB.
#' @param nome_tabela Nome da tabela a ser criada/atualizada no DuckDB.
#' @param nome_duckdb Nome do arquivo .duckdb (padrão "sinasc.duckdb").
importar_sinasc <- function(
    uf          = "BR",
    ano         = 1996:(as.integer(format(Sys.Date(), "%Y")) - 2),
    origem_dir  = paste0(dirname(getwd()), "/bases/sinasc/dbc"),
    destino_dir = paste0(dirname(getwd()), "/bases/sinasc/duckdb"),
    nome_tabela = "sinasc",
    nome_duckdb = "sinasc.duckdb") {
  
  # Todas as UFs válidas (exceto BR e EX)
  ufs_validas <- c("AC","AL","AP","AM","BA","CE","DF","ES","GO","MA",
                   "MT","MS","MG","PA","PB","PR","PE","PI","RJ","RN",
                   "RS","RO","RR","SC","SP","SE","TO")
  
  # Resolve o input de UF
  uf <- toupper(uf)
  
  if ("ALL" %in% uf) {
    uf <- ufs_validas
  }
  
  # Cria a pasta de destino, se não existir
  if (!dir.exists(destino_dir)) {
    dir.create(destino_dir, recursive = TRUE)
  }
  
  # Monta todas as combinações de UF e ano
  combinacoes <- expand_grid(uf = uf, ano = ano)
  
  # Caminho completo do arquivo DuckDB
  caminho_duckdb <- file.path(destino_dir, nome_duckdb)
  
  # Conexão com o DuckDB
  con <- dbConnect(duckdb(), dbdir = caminho_duckdb)
  
  # Remove a tabela se já existir, para reconstruir do zero
  if (dbExistsTable(con, nome_tabela)) {
    dbRemoveTable(con, nome_tabela)
  }
  
  # Função interna — importa um único arquivo DBC
  importar_arquivo <- function(uf, ano) {
    
    nome_arquivo <- paste0("DN", uf, ano, ".DBC")
    caminho      <- file.path(origem_dir, nome_arquivo)
    
    if (!file.exists(caminho)) {
      message("Arquivo não encontrado: ", nome_arquivo)
      return(invisible(NULL))
    }
    
    message("Importando: ", nome_arquivo)
    
    dt <- tryCatch({
      read.dbc(caminho) |> setDT()
    }, error = function(e) {
      message("Erro ao importar ", nome_arquivo, ": ", e$message)
      return(NULL)
    })
    
    if (is.null(dt)) return(invisible(NULL))
    
    # Padroniza os nomes das colunas para minúsculas — elimina conflito de case
    setnames(dt, tolower(names(dt)))
    
    # Adiciona colunas de controle
    dt[, `:=`(
      uf_arquivo  = uf,
      ano_arquivo = ano)]
    
    # Garante todas as colunas como character para evitar conflito de tipos
    dt <- dt[, lapply(.SD, as.character)]
    
    # Corrige o encoding de Latin-1 para UTF-8 em todas as colunas character
    dt <- dt[, lapply(.SD, function(x) {
      iconv(x, from = "latin1", to = "UTF-8", sub = "")
    })]
    
    setDT(dt)
    
    # Se a tabela já existir, sincroniza o schema antes do append
    if (dbExistsTable(con, nome_tabela)) {
      
      colunas_tabela <- dbListFields(con, nome_tabela)
      
      colunas_novas <- setdiff(names(dt), colunas_tabela)
      
      if (length(colunas_novas) > 0) {
        message("Novas colunas detectadas: ", paste(colunas_novas, collapse = ", "))
        
        for (col in colunas_novas) {
          dbExecute(con, paste0(
            "ALTER TABLE ", nome_tabela,
            " ADD COLUMN ", col, " VARCHAR"))
        }
        
        colunas_tabela <- dbListFields(con, nome_tabela)
      }
      
      colunas_faltantes <- setdiff(colunas_tabela, names(dt))
      
      if (length(colunas_faltantes) > 0) {
        dt[, (colunas_faltantes) := NA_character_]
      }
    }
    
    # Salva no DuckDB — append empilha sem sobrescrever
    dbWriteTable(con,
                 name      = nome_tabela,
                 value     = dt,
                 append    = TRUE,
                 overwrite = FALSE)
    
    rm(dt)
    gc()
    
    message(nome_arquivo, " importado com sucesso!")
  }
  
  # Loop sequencial — evita conflitos de escrita simultânea no DuckDB
  walk2(combinacoes$uf, combinacoes$ano, importar_arquivo)
  
  dbDisconnect(con)
  
  message("Importação concluída! Tabela salva em: ", caminho_duckdb)
}