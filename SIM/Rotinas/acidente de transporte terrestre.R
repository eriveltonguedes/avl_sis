


library(duckplyr)



#Acessar a base SIM
con <- DBI::dbConnect(duckdb::duckdb(),
                 dbdir = paste0(dirname(getwd()),"/bases/sim/duckdb/sim_1996_2024.duckdb"), #Nome do database que armazena o SIH
                 read_only = FALSE)
DBI::dbListTables(con)
data <- dplyr::tbl(con, "sim_br")


data |>
  filter(causa_letra == "V" ) |>
  
  count(causabas, sort = TRUE) |> 
  
  collect() |>
  
  print(n = 100)

# As outras posições são CIDs onde conseguimos qualificar o acidente.  






data |>
  #Matém acidentes de transporte terrestre
  filter(causa_letra == "V" & causa_num %in% c(1:89) ) |> 
  #Adiciona variável veículo
  
  mutate(veiculo = case_when(
  #V01-V09 Pedestre traumatizado em um acidente de transporte
  causa_letra == "V" & causa_num %in% c(0:9) ~ "Pedestre", 
  #V10-V19 Ciclista traumatizado em um acidente de transporte
  causa_letra == "V" & causa_num %in% c(10:19) ~ "Ciclista",
  #V20-V29 Motociclista traumatizado em um acidente de transporte
  causa_letra == "V" & causa_num %in% c(20:29) ~ "Motociclista", 
  #V30-V39 Ocupante de triciclo motorizado traumatizado em um acidente de transporte
  causa_letra == "V" & causa_num %in% c(30:39) ~ "Triciclo", 
  #V40-V49 Ocupante de um automóvel traumatizado em um acidente de transporte
  causa_letra == "V" & causa_num %in% c(40:49)  ~ "Automóvel",
  #V50-V59 Ocupante de uma caminhonete traumatizado em um acidente de transporte
  causa_letra == "V" & causa_num %in% c(50:59) ~ "Caminhonete",
  #V60-V69 Ocupante de um veículo de transporte pesado traumatizado em um acidente de transporte
  causa_letra == "V" & causa_num %in% c(60:69) ~ "Veículo de transporte pesado"  
  #V70-V79 Ocupante de um ônibus traumatizado em um acidente de transporte
  causa_letra == "V" & causa_num %in% c(70:79)  ~ "ônibus", 
  #V80-V89 Outros acidentes de transporte terrestre
  causa_letra == "V" & causa_num %in% c(80:89), .default = "Erro" ) )



dbDisconnect(con) ; gc()
rm(list = ls()); gc()