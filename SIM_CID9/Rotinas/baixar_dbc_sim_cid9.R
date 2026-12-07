
#Declarando raíz do projeto
here::i_am("SIM/Rotinas/baixar_dbc_sim.R")

# Download dbcs SIM -------------------------------------------------------
#Chamar função para importar arquivos DBCs do FTP DataSuS 
source(here::here("SIM_CID9","Rotinas","funcao_baixar_dbc_sim_cid9.R"))

#Função para baixar dbcs de todas as causas.
download_dbc_sim_cid9(anos = c(1979:1995), #Período de interesse
               #Pasta destino dos dbcs 
               destino = paste0(dirname(getwd()),"/bases/sim/dbc_cid9") );gc() 
rm(download_dbc_sim_cid9); beepr::beep()