
#Declaração da pasta raiz
here::i_am("SRAG/Rotinas/criacao_srag.R")
#Função para importar, tratar e salvar como duckdb a base SRAG
source(file = here::here("SRAG/Rotinas/funcao_empilhamento_srag.R"))


#Função para importar, tratar e salvar duckdb da base SRAG. 
importar_empilhar_tratar_srag(
  pasta_csv = paste0(dirname(getwd()),"/bases/srag/csv"), #Pasta com csv sobre srag
  pasta_duckdb = paste0(dirname(getwd()),"/bases/srag/duckdb/srag.duckdb"), #Pasta destino do duckdb srag
  tabela = "srag", #Nome da tabela no duckdb srag.
  vars_excluir = c( "PAC_DSCBO", "PAC_COCBO") ); gc()

rm(list = ls()); gc()
beepr::beep(sound = 1); gc()


# #Acessar a base srag
# con <- dbConnect(duckdb::duckdb(),
#                  dbdir = paste0(dirname(getwd()),"/bases/srag/duckdb/srag.duckdb"), #Nome do database que armazena o SIH
#                  read_only = FALSE)
# DBI::dbListTables(con)
# data <- tbl(con, "srag")
# dbDisconnect(con) ; gc()
# rm(list = ls()); gc()

