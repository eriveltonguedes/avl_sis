



#Função para realizar download dos microdados do sinasc.


download_sinasc <- function(
    ufs = "BR",
    anos = 1996:(lubridate::year(Sys.Date()) - 2),
    dir_destino = paste0(
      dirname(getwd()),
      "/bases/sinasc/dbc"
    ),
    overwrite = FALSE
) {
  
  ftp_base <-
    "ftp://ftp.datasus.gov.br/dissemin/publicos/SINASC/1996_/Dados/DNRES"
  
  ufs_disponiveis <- c(
    "AC","AL","AP","AM","BA","CE","DF","ES","GO",
    "MA","MT","MS","MG","PA","PB","PR","PE","PI",
    "RJ","RN","RS","RO","RR","SC","SP","SE","TO"
  )
  
  # Tratamento dos inputs
  ufs <- toupper(ufs)
  
  if (identical(ufs, "ALL")) {
    
    ufs <- ufs_disponiveis
    
  } else if (identical(ufs, "BR")) {
    
    ufs <- "BR"
    
  } else {
    
    ufs_invalidas <- setdiff(
      ufs,
      c(ufs_disponiveis, "BR")
    )
    
    if (length(ufs_invalidas) > 0) {
      
      stop(
        "UF(s) inválida(s): ",
        paste(ufs_invalidas, collapse = ", ")
      )
      
    }
    
  }
  
  dir.create(
    dir_destino,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  arquivos <-
    expand.grid(
      uf = ufs,
      ano = anos,
      stringsAsFactors = FALSE
    )
  
  resultados <-
    purrr::pmap_dfr(
      arquivos,
      function(uf, ano) {
        
        arquivo <- sprintf(
          "DN%s%s.DBC",
          uf,
          ano
        )
        
        url <- paste0(
          ftp_base,
          "/",
          arquivo
        )
        
        destino <- file.path(
          dir_destino,
          arquivo
        )
        
        if (
          file.exists(destino) &&
          !overwrite
        ) {
          
          return(
            tibble::tibble(
              arquivo = arquivo,
              ano = ano,
              uf = uf,
              status = "existente"
            )
          )
          
        }
        
        status <- tryCatch({
          
          download.file(
            url,
            destino,
            mode = "wb",
            quiet = TRUE
          )
          
          "baixado"
          
        }, error = function(e) {
          
          "erro"
          
        })
        
        tibble::tibble(
          arquivo = arquivo,
          ano = ano,
          uf = uf,
          status = status
        )
        
      }
    );gc()
  
  resultados
  
}


