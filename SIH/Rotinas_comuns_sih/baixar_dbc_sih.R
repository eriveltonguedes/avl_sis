#Declarando raíz do projeto
here::i_am("SIH/Rotinas_comuns_sih/baixar_dbc_sih.R")


# Download DBC SIH --------------------------------------------------------
#Chamar função para importar arquivos DBCs do FTP DataSuS 
source(here::here("SIH","Rotinas_comuns_sih","funcao_baixar_dbc_sih.R"))



#Baixar arquivos dbcs SIH
baixar_dbc_sih(anos = c(2008:2025), 
               meses = c(1:12), 
               ufs = c("ALL"), 
               destino = paste0(dirname(getwd()),"/Bases/sih/dbc_reduzida"),
               sih  = "reduzida") #Reduzida, Rejeitada ou Serviços Profissionais.




      "ROTINA NÂO È MAIS MONITORADA NO GITHUB" 
       Se alterar precisa retirar a rotina da lista de ignorado.


rm(baixar_dbc_sih); gc()
