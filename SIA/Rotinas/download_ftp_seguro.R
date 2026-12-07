download_ftp_seguro <- function(url,
                                destfile,
                                tentativas = 3,
                                timeout = 300,
                                sleep = 5) {
  
  # Aumenta timeout global
  old_timeout <- getOption("timeout")
  options(timeout = timeout)
  on.exit(options(timeout = old_timeout), add = TRUE)
  
  for (i in seq_len(tentativas)) {
    
    message("Tentativa ", i, "/", tentativas, ": ", basename(destfile))
    
    ok <- tryCatch(
      {
        download.file(
          url,
          destfile = destfile,
          mode = "wb",
          quiet = TRUE,
          method = "libcurl"
        )
        TRUE
      },
      error = function(e) {
        message("Erro: ", e$message)
        FALSE
      }
    )
    
    # Verificação básica de integridade
    if (ok && file.exists(destfile) && file.size(destfile) > 1000) {
      return(TRUE)
    }
    
    # Remove arquivo parcial
    if (file.exists(destfile)) unlink(destfile)
    
    Sys.sleep(sleep)
  }
  
  FALSE
}
