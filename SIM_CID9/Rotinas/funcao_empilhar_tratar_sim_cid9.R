library(dplyr)
library(purrr)


empilhar_tratar_simcid9 <- function(
    pasta_origem,
    anos = 1979:1995
) {
  
  # Criar nomes dos arquivos
  arquivos <- paste0(
    "DOEXT",
    substr(anos, 3, 4),
    ".DBC")
  
  caminhos <- file.path(pasta_origem, arquivos)
  
  # Verificar existência
  arquivos_existentes <- caminhos[file.exists(caminhos)]
  
  if (length(arquivos_existentes) == 0) {
    stop("Nenhum arquivo encontrado na pasta especificada.")
  }
  
  message("Arquivos encontrados: ", length(arquivos_existentes))
  
  # Ler e empilhar
  base_final <- map_dfr(arquivos_existentes, .progress = TRUE, function(arq) {
    
    message("Lendo: ", basename(arq))
    
    df <- read.dbc::read.dbc(arq) |>
      janitor::clean_names()
    
    # Extrair ano corretamente
    ano2 <- as.integer(substr(basename(arq), 6, 7))
    
    ano <- ifelse(ano2 <= 30, 2000 + ano2, 1900 + ano2)
    
    df$ano <- ano
    
    df
  })
  
  return(base_final)
}



