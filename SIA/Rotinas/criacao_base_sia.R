

#Declaração da pasta raiz. Informo onde está a rotina utilizada
here::i_am("SIA/Rotinas/criacao_base_sia.R")

#Rotina de atualização da tabela de municípios
source(file = here::here("Rotinas Gerais","funcao_importar_munics.R"))

#Rotina para atualizar base de procedimentos. 
source(file = here::here("Rotinas Gerais","funcao_cod_procedimentos_SUS.R"))

#Função para empilhar e tratar os dbcs
source(file = here::here("SIA","Rotinas","funcao_criação_base_sia_duckdb2.R"))


importar_empilhar_salvar_sia(
  anos = c(2025:2025),
  mes = c(1:2),
  uf = c("ALL"),
  pasta_dbc = paste0(dirname(getwd()),"/bases/sia/dbc"),
  pasta_duckdb = paste0(dirname(getwd()),"/bases/sia/duckdb/sia.duckdb"),
  tabela = "sia_pa",
  bloco_tamanho = 6,
  workers = 6)
  #workers = future::availableCores() - 2)


con <- DBI::dbConnect(duckdb::duckdb(),
                      dbdir = paste0(dirname(getwd()),"/bases/sia/duckdb/sia.duckdb"), #Nome do database que armazena o SIH
                      read_only = FALSE)

#Tabelas na conexão de interesse.
DBI::dbListTables(con)

data <- 
  tbl(con, "sia_pa")


DBI::dbDisconnect(con, shutdown = TRUE) ; gc()
rm(list = setdiff(ls(), c("ocupacao","munics","procedimentos") ) ); gc()



# 3. Remova o arquivo
file.remove(paste0(dirname(getwd()),"/bases/sia/duckdb/sia.duckdb"))
beepr::beep(sound = 1)
