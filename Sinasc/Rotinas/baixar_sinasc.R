


#Declarando pasta raiz
here::i_am("Sinasc/Rotinas/baixar_sinasc.R")

#Chamar função de interesse
source(here::here("Sinasc/Rotinas/funcao_sinasc_baixar_dbc_ftp.R"))


#Realizar download de microdados.
download_sinasc( 
    ufs = "BR",
    anos = 1996:(lubridate::year(Sys.Date()) - 2),
    dir_destino = paste0(
      dirname(getwd()),
      "/bases/sinasc/dbc") )
