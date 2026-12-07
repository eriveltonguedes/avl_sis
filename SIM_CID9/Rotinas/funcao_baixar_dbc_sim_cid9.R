




download_dbc_sim_cid9 <- function(anos = c(1979:1995), 
                             destino = paste0(dirname(getwd()),"/bases/sim/dbc_cid9")) {
  
  if (!dir.exists(destino)) {
    dir.create(destino, recursive = TRUE)
  }
  
  base_url <- "ftp://ftp.datasus.gov.br/dissemin/publicos/SIM/CID9/DOFET/"
  
  for (ano in anos) {
    
    ano2 <- substr(ano, 3, 4)
    arquivo <- paste0("DOEXT", ano2, ".DBC")
    
    url <- paste0(base_url, arquivo)
    destfile <- file.path(destino, arquivo)
    
    if (file.exists(destfile)) {
      message("Arquivo já existe: ", arquivo)
      next
    }
    
    message("Baixando: ", arquivo)
    
    tryCatch({
      download.file(url, destfile, mode = "wb")
    }, error = function(e) {
      message("Erro: ", arquivo)
    })
  }
}

