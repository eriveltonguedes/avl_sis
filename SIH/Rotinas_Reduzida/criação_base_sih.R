

                  ###Empilhamento e tratamento da base SIH### 
Necessário atualizar a base de procedimentos 
Tabela procedimentos é salva na pasta bases gerias e utilizada no tratamento.

#Declaração da pasta raiz do projeto. Digo onde minha rotina está.
here::i_am("SIH/Rotinas_Reduzida/criação_base_sih.R")

#Rotina de atualização da tabela de municípios
source(file = here::here("Rotinas Gerais","funcao_importar_munics.R"))

#Rotina para atualizar base de procedimentos. 
source(file = here::here("Rotinas Gerais","funcao_cod_procedimentos_SUS.R"))

#Função para empilhar e tratar os dbcs
source(file = here::here("SIH","Rotinas_Reduzida","funcao_criação_base_sih_reduzida2.R"))
#Essa função vai importar a tabela de procedimentos e a tabela de municípios.

#Todas as UFs, todos os meses, 1996–2025
importar_empilhar_salvar_sih(
  pasta_dbc = paste0(dirname(getwd()),"/bases/sih/dbc_reduzida"),
  pasta_duckdb = paste0(dirname(getwd()),"/bases/sih/duckdb"),
  nome_duckdb = "sih_teste.duckdb",
  tabela = "sih",
  ufs = "ALL", #UFs de interesse
  ano = c(2008:2025), #Ano de interesse
  mes = c(1:12), #Mes de interesse
  variaveis = NULL, #Variáveis de interesse
  vars_excluir = vars_excluir, #Variáveis que serão excluídas
  bloco_tamanho = 12, #Nº de dbcs que serão empilhados e tratados.
  workers = future::availableCores() - 2) #Workers
rm(list = ls())






con <- DBI::dbConnect(duckdb::duckdb(),
                 dbdir = paste0(dirname(getwd()),"/bases/sih/duckdb/sih_2008_2025.duckdb"), #Nome do database que armazena o SIH
                 read_only = FALSE)


DBI::dbListTables(con)

data <- 
  tbl(con, "sim_br")



DBI::dbDisconnect(con) ; gc()
rm(list = ls()); gc()
