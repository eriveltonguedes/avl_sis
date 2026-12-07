

#Declarando raíz do projeto
here::i_am("SIM/Rotinas/baixar_dbc_sim.R")



# Download dbcs SIM -------------------------------------------------------
#Chamar função para importar arquivos DBCs do FTP DataSuS 
source(here::here("SIM","Rotinas","funcao_sim_baixar_dbc_ftp.R"))

#Função para baixar dbcs de todas as causas.
baixar_dbc_sim(anos = c(2021), #Período de interesse
               #Pasta destino dos dbcs 
              destino = paste0(dirname(getwd()),"/Bases/sim/dbc") ) 
rm(baixar_dbc_sim)



