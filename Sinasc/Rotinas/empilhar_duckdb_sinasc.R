
#Pasta raiz
here::i_am("Sinasc/Rotinas/empilhar_duckdb_sinasc.R")
#Carrega função de empilhamento
source(here::here("Sinasc/Rotinas/funcao_empilhar_salvar_duckdb_sinasc.R"))


importar_sinasc( 
    uf          = "BR",
    ano         = 1996:(as.integer(format(Sys.Date(), "%Y")) - 2),
    origem_dir  = paste0(dirname(getwd()), "/bases/sinasc/dbc"),
    destino_dir = paste0(dirname(getwd()), "/bases/sinasc/duckdb"),
    nome_tabela = "sinasc",
    nome_duckdb = "sinasc.duckdb")

