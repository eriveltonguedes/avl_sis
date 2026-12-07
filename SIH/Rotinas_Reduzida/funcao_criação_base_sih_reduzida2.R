

#A função organiza as funções de empilhamento e tratamento da base dbcs do SIH. 

#Declaração da pasta raiz.
here::i_am("SIH/Rotinas_Reduzida/funcao_criação_base_sih_reduzida2.R")

#Importação funções de tratamento e leitura.
source(file = here::here("SIH","Rotinas_Reduzida","funcao_tratamento_empilhamento_sih.R"))


#Variáveis excluídas. Estão zeradas.
vars_excluir <- c("GESTOR_DT","VAL_SADT","VAL_RN","VAL_ACOMP","VAL_ORTP",
                  "VAL_SANGUE","VAL_SADTSR","VAL_TRANSP","VAL_OBSANG","VAL_PED1AC","RUBRICA",
                  "NUM_PROC","TOT_PT_SP","CPF_AUT","GESTOR_CPF","INFEHOSP")


importar_empilhar_salvar_sih <- function(
    pasta_dbc, #Endereço dos dbcs
    pasta_duckdb,#Endereço para salvar o duckdb
    nome_duckdb,#Nome do arquivo duckdb
    tabela, #Nome da tabela a ser salva no duckdb
    ufs = "ALL", #UFs de interesse
    ano = NULL, #Ano de interesse
    mes = NULL, #Mes de interesse
    variaveis = NULL, #Variáveis de interesse
    vars_excluir, #Variáveis que serão excluídas
    bloco_tamanho = 12, #Nº de dbcs que serão empilhados e tratados.
    workers = future::availableCores() - 2 #Workers
) {
  
  tictoc::tic()
  # ------------------------------------------------------------------
  # Validações
  if (is.null(ano)) stop("Erro: `ano` é obrigatório.", call. = FALSE)
  if (is.null(mes)) stop("Erro: `mes` é obrigatório.", call. = FALSE)
  if (missing(vars_excluir)) {
    stop("Erro: `vars_excluir` deve ser informado.", call. = FALSE)
  }
  
  # ------------------------------------------------------------------
  # Normalização UFs
  ufs_todas <- c(
    "AC","AL","AM","AP","BA","CE","DF","ES","GO","MA","MG","MS",
    "MT","PA","PB","PE","PI","PR","RJ","RN","RO","RR","RS","SC",
    "SE","SP","TO"
  )
  
  if (length(ufs) == 1 && toupper(ufs) == "ALL") {
    ufs <- ufs_todas
  } else {
    ufs <- toupper(ufs)
  }
  
  # ------------------------------------------------------------------
  # Normalização ano / mês
  anos_arq  <- sprintf("%02d", ano %% 100)
  meses_arq <- sprintf("%02d", mes)
  
  # ------------------------------------------------------------------
  # Lista arquivos
  arquivos <- list.files(
    pasta_dbc,
    pattern = "\\.dbc$",
    full.names = TRUE
  )
  
  arquivos <- arquivos[
    substr(basename(arquivos), 3, 4) %in% ufs &
      substr(basename(arquivos), 5, 6) %in% anos_arq &
      substr(basename(arquivos), 7, 8) %in% meses_arq
  ]
  
  if (length(arquivos) == 0) {
    stop("Erro: nenhum arquivo encontrado.", call. = FALSE)
  }
  
  # ------------------------------------------------------------------
  # Blocos
  blocos <- split(
    arquivos,
    ceiling(seq_along(arquivos) / bloco_tamanho)
  )
  
  # ------------------------------------------------------------------
  # DuckDB
  caminho_duckdb <- file.path(pasta_duckdb, nome_duckdb)
  
  con <- DBI::dbConnect(
    duckdb::duckdb(),
    dbdir = caminho_duckdb,
    read_only = FALSE
  )
  
  on.exit({
    DBI::dbDisconnect(con, shutdown = TRUE)
  }, add = TRUE)
  
  colunas_tabela <- NULL
  tabela_criada <- FALSE
  
  # ------------------------------------------------------------------
  # Paralelização
  future::plan(future::multisession, workers = workers)
  
  on.exit({
    future::plan(future::sequential)
  }, add = TRUE)
  
  # ------------------------------------------------------------------
  # Loop por blocos
  for (i in seq_along(blocos)) {
    
    message("Processando bloco ", i, " de ", length(blocos))
    
    dados_bloco <- future.apply::future_lapply(
      blocos[[i]],
      FUN = worker_sih,
      variaveis = variaveis,
      vars_excluir = vars_excluir,
      future.packages = c("data.table", "read.dbc", "stringr")
    )
    
    tmp <- data.table::rbindlist(
      dados_bloco,
      use.names = TRUE,
      fill = TRUE
    ) |>
      janitor::clean_names()
    
    # --------------------------------------------------------------
    # DuckDB: cria tabela ou append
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
        message(
          "Novas colunas detectadas: ",
          paste(novas_colunas, collapse = ", ")
        )
        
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
  
  message(
    "Importação concluída. DuckDB salvo em: ",
    caminho_duckdb,
    " | Tabela: ",
    tabela
  )
  
  invisible(NULL)
  beepr::beep();tictoc::toc()  
}

