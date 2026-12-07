empilhar_srag <- function(
    caminho_csv,
    vars_excluir = NULL,
    threads = parallel::detectCores() - 2
) {
  
  # ------------------------------------------------------------------
  # Configuração de threads
  data.table::setDTthreads(threads)
  
  tictoc::tic()
  
  # ------------------------------------------------------------------
  # Listar arquivos
  arquivos <- list.files(
    path = caminho_csv,
    pattern = "\\.csv$",
    full.names = TRUE
  )
  
  if (length(arquivos) == 0) {
    stop("Nenhum arquivo CSV encontrado no caminho informado.")
  }
  
  message("Arquivos encontrados: ", length(arquivos))
  
  # ------------------------------------------------------------------
  # Barra de progresso
  pb <- progress::progress_bar$new(
    format = "  Empilhando SRAG [:bar] :percent | Arquivo :current/:total | ETA: :eta",
    total = length(arquivos),
    clear = FALSE,
    width = 60
  )
  
  # ------------------------------------------------------------------
  # Objeto acumulador
  base_srag <- NULL
  
  # ------------------------------------------------------------------
  # Loop incremental
  for (i in seq_along(arquivos)) {
    
    pb$tick()
    
    dt <- data.table::fread(
      arquivos[i],
      sep = ";",
      colClasses = "character",
      drop = vars_excluir,
      showProgress = FALSE
    )
    
    # --------------------------------------------------------------
    # 🔹 INSERIR TRATAMENTO AQUI (se desejar)
    # Exemplo:
    # dt[, DT_NOTIFIC := as.IDate(DT_NOTIFIC)]
    
    # --------------------------------------------------------------
    # Empilhamento incremental eficiente
    if (is.null(base_srag)) {
      
      base_srag <- dt
      
    } else {
      
      base_srag <- data.table::rbindlist(
        list(base_srag, dt),
        use.names = TRUE,
        fill = TRUE
      )
    }
    
    rm(dt)
    gc(verbose = FALSE)
  }
  
  # ------------------------------------------------------------------
  # Limpeza de nomes (sem cópia grande)
  data.table::setnames(
    base_srag,
    janitor::make_clean_names(names(base_srag))
  )
  
  # ------------------------------------------------------------------
  # Finalização
  tictoc::toc()
  beepr::beep()
  
  rm(arquivos, pb)
  gc(verbose = FALSE)
  
  return(base_srag)
}