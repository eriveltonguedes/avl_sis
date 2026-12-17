library(tidyverse)
library(janitor)


#Declarando pasta raiz
here::i_am("Rotinas/Mulher/censo_religiao.R")

#Importando população religiosa
data.table::fread("C:/Users/gabli/Desktop/tabela6417.csv") |>
  clean_names() |>
  rename(cod_munic = cod, munic = municipio,
         relig = religiao, prop_relig = total) |> 
  #Transformações
  mutate(
  #Mantém seis dígitos
  cod_munic = cod_munic %/% 10 |> as_factor(),
  #Transforma em factor
  across(.cols = c(munic,sexo,relig), 
         .fns = ~ as_factor(.x) ) ) -> base_censo




# Taxa de violência doméstica ---------------------------------------------
#Declarando pasta raiz
here::i_am("Rotinas/Mulher/censo_religiao.R")
#Importando base
load(paste0(dirname(getwd()),"/bases/sinan_violencia/sinan_14_24_transtorno.RData") )
#Ano do censo
year <- 2022

  
sinan |>
  filter(grupo_viol != "Doméstica" &  cs_sexo == "F" & ano_not %in% year) |> 
  summarise(n = n(), 
            n_sex = sum(t_viol == "V.Sexual"), .by = id_mn_resi) |> as_tibble() |>  
  
  left_join(x = _ , y = 

#pop_censo <-
readxl::read_excel("C:/Users/gabli/Desktop/pop_censo.xlsx", 
                   sheet = "Planilha1") |> 
  
  select(!c(munic)) |>
  
  rename(cod_munic = Cód., 
         pop_h = Homens, 
         pop_m = Mulheres) |>
  
  #Exclusão Brasil
  filter(cod_munic != "1") |>
  
  mutate(cod_munic = str_sub(cod_munic,1,6) |> as_factor() ), by = join_by("id_mn_resi"== "cod_munic") )  |>
  
  #Transformações na base sinan
  mutate(tx_not = (n/pop_m)*100000,
         tx_sx = (n_sex/pop_m)*100000) -> base_sinan




# Join Sinan x Censo ------------------------------------------------------


left_join(x = base_censo,
          y = base_sinan,
          by = join_by("cod_munic" == "id_mn_resi")) -> base



base |>
  filter(sexo == "Mulheres" & relig == "Umbanda e Candomblé") |>
  ggplot() +
  geom_point(aes(x = prop_relig, y = tx_not)) + geom_smooth(aes(x = prop_relig, y = tx_not))
