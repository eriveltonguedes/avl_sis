#Declaração de pasta raiz
here::i_am("SRAG/Rotinas/funcao_empilhamento_srag.R")
#Importação da função de tratamento
source(file = here::here("SRAG/Rotinas/funcao_tratamento_srag.R"))

library(tidyverse)
Sys.setLanguage('en')
library(data.table)
library(duckdb)
library(DBI)



importar_empilhar_tratar_srag <- function(
    pasta_csv,
    pasta_duckdb,
    tabela = "srag",
    vars_excluir = NULL
) {
  
  tictoc::tic()

  
  # Conexão com DuckDB
  con <- dbConnect(
    duckdb(),
    dbdir = pasta_duckdb,
    read_only = FALSE
  )
  
  on.exit(dbDisconnect(con, shutdown = TRUE))
  
  # Lista de arquivos CSV
  arquivos <- list.files(
    path = pasta_csv,
    pattern = "\\.csv$",
    full.names = TRUE
  )
  
  if (length(arquivos) == 0) {
    stop("Nenhum arquivo CSV encontrado.")
  }
  
  # Controle de colunas
  colunas_sim <- NULL
  tabela_criada <- FALSE
  
  for (arq in arquivos) {
    
    message("Importando e tratando: ", basename(arq))
    
    # 1. Importação
    tmp <- fread(
      arq,
      sep = ";",
      drop = vars_excluir,
      colClasses = "character",
      showProgress = TRUE) |> 
      #Adiciona id ao arquivo importado
      mutate(
        id = stringr::str_extract(
          basename(arq),
          "[0-9-]+" ) ) |>
    #Tratamento
    tratar_srag() |>
    #Limpeza nomes
    janitor::clean_names(); gc()
    
    # # 3. Remover variáveis indesejadas
    # if (!is.null(vars_excluir)) {
    #   cols_exist <- intersect(toupper(vars_excluir), toupper(names(tmp)))
    #   cols_exist <- names(tmp)[toupper(names(tmp)) %in% cols_exist]
    #   tmp[, (cols_exist) := NULL]
    # }
    
    
    # 5. Criar tabela (primeira vez)
    if (!tabela_criada) {
      
      dbWriteTable(
        con,
        name = tabela,
        value = tmp,
        overwrite = TRUE
      )
      
      colunas_sim <- names(tmp)
      tabela_criada <- TRUE
      
    } else {
      
      # 6. Detectar novas colunas
      novas_colunas <- setdiff(names(tmp), colunas_sim)
      
      if (length(novas_colunas) > 0) {
        message("Novas colunas detectadas: ", paste(novas_colunas, collapse = ", "))
        
        for (col in novas_colunas) {
          dbExecute(
            con,
            sprintf("ALTER TABLE %s ADD COLUMN %s TEXT", tabela, col)
          )
        }
        
        colunas_sim <- union(colunas_sim, novas_colunas)
      }
      
      # 7. Ajustar colunas faltantes no dataset
      cols_missing_data <- setdiff(colunas_sim, names(tmp))
      
      if (length(cols_missing_data) > 0) {
        for (col in cols_missing_data) {
          tmp[, (col) := NA_character_]
        }
      }
      
      # 8. Ordenar colunas
      tmp <- tmp[, colunas_sim, with = FALSE]
      
      # 9. Append
      dbWriteTable(
        con,
        name = tabela,
        value = tmp,
        append = TRUE
      )
    }
    
    rm(tmp)
    gc()
  }
  
  tictoc::toc()
  
  message("Importação concluída! DuckDB salvo em: ", pasta_duckdb,
          " | Tabela: ", tabela)
}