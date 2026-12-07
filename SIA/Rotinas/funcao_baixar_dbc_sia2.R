
source(here::here("SIA","Rotinas","download_ftp_seguro.R"))

baixar_dbc_sia <- function(anos,
                           meses,
                           ufs = "ALL",
                           tipo = "PA",
                           destino = "dados_sihsus/") {
  
  library(RCurl)
  library(stringr)
  library(digest)
  
  # ------------------------------------------------------------------
  # Criar diretório de destino
  if (!dir.exists(destino)) dir.create(destino, recursive = TRUE)
  
  # ------------------------------------------------------------------
  # FTP Datasus
  ftp_url <- "ftp://ftp.datasus.gov.br/dissemin/publicos/SIASUS/200801_/Dados/"
  
  message("Listando arquivos disponíveis no FTP...")
  arquivos <- getURL(
    ftp_url,
    ftp.use.epsv = FALSE,
    dirlistonly = TRUE,
    timeout = 120,
    connecttimeout = 60
  )
  
  lista_arquivos <- unlist(strsplit(arquivos, "\r\n"))
  
  # ------------------------------------------------------------------
  # UFs
  if (identical(ufs, "ALL")) {
    ufs <- c("AC","AL","AM","AP","BA","CE","DF","ES","GO","MA",
             "MG","MS","MT","PA","PB","PE","PI","PR","RJ","RN",
             "RO","RR","RS","SC","SE","SP","TO")
  }
  ufs <- toupper(ufs)
  
  # ------------------------------------------------------------------
  # Ano e mês
  anos_str  <- sprintf("%02d", anos %% 100)
  meses_str <- sprintf("%02d", meses)
  
  # ------------------------------------------------------------------
  # Tipos de SIA
  tipo <- toupper(tipo)
  
  mapa_tipos <- c(
    PA   = "PA",  # Produção ambulatorial
    BPAI = "BI",  # BPA Individualizado
    AM   = "AM"   # APAC Medicamentos
  )
  
  if (!tipo %in% names(mapa_tipos)) {
    stop("Erro: tipo inválido. Use PA, BPAI ou AM.", call. = FALSE)
  }
  
  prefixo <- mapa_tipos[tipo]
  
  # ------------------------------------------------------------------
  # Loop principal
  for (uf in ufs) {
    
    message("\n==============================")
    message("Processando UF: ", uf)
    
    for (ano in anos_str) {
      for (mes in meses_str) {
        
        padrao <- paste0("^", prefixo, uf, ano, mes, "[A-Za-z]*\\.dbc$")
        
        arquivos_filtrados <- lista_arquivos[
          stringr::str_detect(lista_arquivos, padrao)
        ]
        
        if (length(arquivos_filtrados) == 0) {
          message("Nenhum arquivo encontrado para ", uf, "-", ano, mes)
          next
        }
        
        for (arquivo in arquivos_filtrados) {
          
          url_completa <- paste0(ftp_url, arquivo)
          destino_arquivo <- file.path(destino, arquivo)
          
          # ----------------------------------------------------------
          # Caso o arquivo já exista → verificar atualização
          if (file.exists(destino_arquivo)) {
            
            hash_local <- digest(destino_arquivo, algo = "sha256", file = TRUE)
            temp_file <- tempfile(fileext = ".dbc")
            
            ok <- download_ftp_seguro(
              url = url_completa,
              destfile = temp_file
            )
            
            if (!ok) {
              message("Falha ao verificar atualização: ", arquivo)
              next
            }
            
            hash_remoto <- digest(temp_file, algo = "sha256", file = TRUE)
            
            if (hash_local == hash_remoto) {
              message("Arquivo idêntico: ", arquivo, " (Ignorado)")
              unlink(temp_file)
              next
            }
            
            message("Arquivo atualizado detectado: ", arquivo)
            file.copy(temp_file, destino_arquivo, overwrite = TRUE)
            unlink(temp_file)
            
          } else {
            
            # ----------------------------------------------------------
            # Download novo
            message("Baixando: ", arquivo)
            
            ok <- download_ftp_seguro(
              url = url_completa,
              destfile = destino_arquivo
            )
            
            if (!ok) {
              message("Falha definitiva no download: ", arquivo)
              next
            }
            
            message("Arquivo salvo em: ", destino_arquivo)
          }
          
          gc()
        }
      }
    }
  }
  
  beepr::beep();gc()
  message("\nTodos os downloads concluídos!")
}
