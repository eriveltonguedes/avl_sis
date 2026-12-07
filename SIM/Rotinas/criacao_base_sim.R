

#Declaração pasta raiz
here::i_am("SIM/Rotinas/criacao_base_sim.R")
#Rotina de importar dbc, empilhar, transformar e salvar como DBC
source(file = here::here("SIM","Rotinas","funcao_criacao_base_sim_duckdb.R"))


importar_empilhar_salvar_sim(
  anos_lista = c(1996:2024),
  pasta_dbc = paste0(dirname(getwd()),"/bases/sim/dbc"), 
  pasta_duckdb = paste0(dirname(getwd()),"/bases/sim/duckdb/sim_1996.duckdb"),
  tabela = "sim_br")
rm(list = ls()); gc()
beepr::beep(sound = 1); gc()





#Acessar a base SIM
# con <- dbConnect(duckdb::duckdb(),
#                  dbdir = paste0(dirname(getwd()),"/bases/sim/duckdb/sim.duckdb"), #Nome do database que armazena o SIH
#                  read_only = FALSE)
# DBI::dbListTables(con)
# data <- tbl(con, "sim_br")
# dbDisconnect(con) ; gc()
# rm(list = ls()); gc()
