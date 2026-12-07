
#Declarando pasta raiz
here::i_am("SIM_CID9/Rotinas/empilhar_tratar_sim_cid9.R")

#Importa função de empilhar.
source(here::here("SIM_CID9","Rotinas","funcao_empilhar_tratar_sim_cid9.R"))

base <- 
  empilhar_tratar_simcid9(
  pasta_origem = paste0(dirname(getwd()),"/bases/sim/dbc_cid9"),
  anos = 1979:1995);gc()
rm(empilhar_tratar_simcid9);beepr::beep()