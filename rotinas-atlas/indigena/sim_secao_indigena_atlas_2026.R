# Homicídio Indígena ------------------------------------------------------
library(tidyverse)
library(janitor)

#Pasta raiz
here::i_am("Rotinas/Indigena/sim_secao_indigena_atlas_2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2);gc()


#Contagem de homicídios registrados, por ano e UF
sim_doext |> 
  
  #Filtro das intenções de interesse.
  filter(intencao_homic == "Homicídio" & def_racacor == "Indigena" ) |> 
  
  #Poderia adcionar total brasil. Mas precisa adicionar brasil na pop. Vou acrescentar Brasil após juntas as bases.
  count(ano, cod_uf_resd, def_uf_resd, name = "homicidio") |>
  #Sim duckdb
  mutate(cod_uf_resd = cod_uf_resd |> as.integer() ) -> homic


##Importando população de indígenas
#Caminho do excel com pnadc
excel_pnadc <- paste0(dirname(getwd()),"/bases/populacao/Pop_Geral_UFs_PNADc.xlsx")

#Importação e empilhando os últimos dez anos da PNADc
pop_pnadc <- map_dfr(
  #Tail informa que desejamos os últimos dez anos da pnadc
  .x = tail(readxl::excel_sheets(excel_pnadc), 11),
  
  ~ readxl::read_excel(path = excel_pnadc, sheet = .x) ) |>
  
  #Selecionando população negra
  select(uf = UF,ano, pop = "Pop.Indígena")
rm(excel_pnadc)

#Tratamento base com população PNADc
pop_pnadc |> 
  #Excluindo as regiões. Não utilizado
  filter(!(uf %in% c("Norte","Centro Oeste","Nordeste","Sudeste","Sul"))) |>
  #Incluindo código das UFs
  mutate(cod_ibge = recode(uf, "Rondônia" = 11,"Acre" = 12, "Amazonas" = 13, "Roraima" = 14, "Pará" = 15, "Amapá" = 16,
                           "Maranhão" = 21, "Piauí" = 22, "Ceará" = 23, "Rio Grande do Norte" = 24, "Paraíba" = 25, 
                           "Pernambuco" = 26, "Alagoas" = 27, "Sergipe" = 28, "Bahia" = 29, "Minas Gerais" = 31,
                           "Espírito Santo" = 32, "Rio de Janeiro" = 33, "São Paulo" = 35, "Paraná" = 41, "Santa Catarina" = 42,
                           "Rio Grande do Sul" = 43, "Mato Grosso do Sul" = 50, "Mato Grosso" = 51, "Goiás" = 52,
                           "Distrito Federal" = 53, "Tocantins" = 17), .before=uf,
         #Transofrmando em factor variáveis desejadas
         ano = ano |> as_factor(),
         uf = uf |> as_factor() ) -> pop_pnadc

#Join homicídios e população.  
left_join(x = pop_pnadc, y = homic , by = join_by("ano", "cod_ibge" == "cod_uf_resd", "uf" == "def_uf_resd" ) ) |>
  #Colocando zeros nas UFs com zeros homicídios.
  mutate(homicidio = homicidio |> replace_na(0) ) |>
  #O código da UF não é mais necessário
  select(!c(cod_ibge) ) -> base
rm(homic,pop_pnadc)

#Acrescentando total Brasil e criando taxas
base %>%
  bind_rows(. |>
              summarise(uf="Brasil" |> as.factor(),
                        pop = sum(pop),
                        homicidio = sum(homicidio), .by=ano) ) |> 
  #Taxa de homicídio. Padrão Atlas. A taxa somente com uma casa decimal.
  mutate(
    tx_homic = format(round((homicidio/pop)*100000,digits = 1) ) |> as.double() ) -> base

#Tabela formato wide do número de homicídios de indígenas
base |> select(ano,uf,homicidio) |>
  pivot_wider(names_from = ano, values_from = homicidio, values_fill = 0) %>%
  
  #Variações
  mutate(
    #Anual
    "{names(.)[ncol(.)-1]} a {names(.)[ncol(.)]}" := 
      format(round((.[[ncol(.)]] - .[[ncol(.)-1]]) / .[[ncol(.)-1]] * 100, 1), decimal.mark = ","), 
    
    #Cinco anos
    "{names(.)[7]} a {names(.)[ncol(.)]} " := 
      format(round((.[[ncol(.)]] - .[[7]]) / .[[7]] * 100, 1), decimal.mark = ","),
    
    #Dez anos 
    "{names(.)[2]} a {names(.)[ncol(.)]}" := 
      format(round((.[[ncol(.)]] - .[[2]]) / .[[2]] * 100, 1), decimal.mark = ",") )  |>
  
  #Ordenando a linha da tabela seguindo o padrão Atlas.
  slice(match(c("Brasil", "Acre", "Alagoas", "Amapá", "Amazonas", "Bahia","Ceará","Distrito Federal","Espírito Santo","Goiás",
                "Maranhão","Mato Grosso","Mato Grosso do Sul","Minas Gerais","Pará","Paraíba","Paraná","Pernambuco","Piauí",
                "Rio de Janeiro","Rio Grande do Norte","Rio Grande do Sul","Rondônia","Roraima","Santa Catarina","São Paulo",
                "Sergipe","Tocantins"),uf) ) |>
  # Converte as colunas numéricas para caracteres e substitui pontos por vírgulas.
  #Assim fica mais fácil converter para numérico no excel.
  mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ","))) %>%
  #Nota de rodapé
  add_row(
    uf = "Fonte: MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de homicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X85-Y09 e Y35 - Y36, ou seja, óbitos causados por agressão, intervenção legal e operações de guerra.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Número de homicídios de indígenas, por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x = _ , "base/homic/base/n_homicidio_indigena_uf_br.xlsx")


#Tabela formato wide da taxa de homicídios de indígenas.
base |> select(ano, def_uf_resd = uf, tx_homic) |>
  pivot_wider(names_from = ano, values_from = tx_homic, values_fill = 0) %>%
  #Variações
  mutate(
    #Anual
    "{names(.)[ncol(.)-1]} a {names(.)[ncol(.)]}" := 
      format(round((.[[ncol(.)]] - .[[ncol(.)-1]]) / .[[ncol(.)-1]] * 100, 1), decimal.mark = ","), 
    
    #Cinco anos
    "{names(.)[7]} a {names(.)[ncol(.)]} " := 
      format(round((.[[ncol(.)]] - .[[7]]) / .[[7]] * 100, 1), decimal.mark = ","),
    
    #Dez anos 
    "{names(.)[2]} a {names(.)[ncol(.)]}" := 
      format(round((.[[ncol(.)]] - .[[2]]) / .[[2]] * 100, 1), decimal.mark = ",") )  |>
  
  #Ordenando a linha da tabela seguindo o padrão Atlas.
  slice(match(c("Brasil", "Acre", "Alagoas", "Amapá", "Amazonas", "Bahia","Ceará","Distrito Federal","Espírito Santo","Goiás",
                "Maranhão","Mato Grosso","Mato Grosso do Sul","Minas Gerais","Pará","Paraíba","Paraná","Pernambuco","Piauí",
                "Rio de Janeiro","Rio Grande do Norte","Rio Grande do Sul","Rondônia","Roraima","Santa Catarina","São Paulo",
                "Sergipe","Tocantins"),def_uf_resd) ) |>
  # Converte as colunas numéricas para caracteres e substitui pontos por vírgulas.
  #Assim fica mais fácil converter para numérico no excel.
  mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ","))) %>%
  add_row(
    def_uf_resd = "Fonte: IBGE - Pesquisa Nacional por Amostra de Domicílios Contínua (PNADc) e MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de homicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X85-Y09 e Y35 - Y36, ou seja, óbitos causados por agressão, intervenção legal e operações de guerra.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Taxa de homicídios de indígenas, por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x= _ , "base/homic/base/tx_homicidio_indigena_uf_br.xlsx") 
rm(list = ls())



# Homicídio de não indígena -----------------------------------------------
library(tidyverse)
library(janitor)

#Pasta raiz
here::i_am("Rotinas/Indigena/sim_secao_indigena_atlas_2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2);gc()


#Contagem de homicídios registrados de não indígenas, por ano e UF
sim_doext |> 
  
  #Filtro das intenções de interesse.
  filter(intencao_homic == "Homicídio" & def_racacor %in% c("Amarela", "Branca", "Parda" , "Preta") ) |> 
  
  #Poderia adcionar total brasil. Mas precisa adicionar brasil na pop. Vou acrescentar Brasil após juntas as bases.
  count(ano, cod_uf_resd, def_uf_resd, name = "homicidio") |>
  #Sim duckdb
  mutate(cod_uf_resd = cod_uf_resd |> as.integer() ) -> homic


##Importando população de não indígenas
#Caminho do excel com pnadc
excel_pnadc <- paste0(dirname(getwd()),"/bases/populacao/PNADc/Pop_Geral_UFs_PNADc.xlsx")

#Importação e empilhando os últimos dez anos da PNADc
pop_pnadc <- map_dfr(
  #Tail informa que desejamos os últimos dez anos da pnadc
  .x = tail(readxl::excel_sheets(excel_pnadc), 11),
  
  ~ readxl::read_excel(path = excel_pnadc, sheet = .x) ) |>
  
  #Selecionando populações 
  select(uf = UF,ano,  Pop,  "Pop.Indígena") |>
  mutate(pop_nao_indgena = Pop - Pop.Indígena, .keep = "unused")
rm(excel_pnadc)

#Tratamento base com população PNADc
pop_pnadc |> 
  #Excluindo as regiões. Não utilizado
  filter(!(uf %in% c("Norte","Centro Oeste","Nordeste","Sudeste","Sul"))) |>
  #Incluindo código das UFs
  mutate(cod_ibge = recode(uf, "Rondônia" = 11,"Acre" = 12, "Amazonas" = 13, "Roraima" = 14, "Pará" = 15, "Amapá" = 16,
                           "Maranhão" = 21, "Piauí" = 22, "Ceará" = 23, "Rio Grande do Norte" = 24, "Paraíba" = 25, 
                           "Pernambuco" = 26, "Alagoas" = 27, "Sergipe" = 28, "Bahia" = 29, "Minas Gerais" = 31,
                           "Espírito Santo" = 32, "Rio de Janeiro" = 33, "São Paulo" = 35, "Paraná" = 41, "Santa Catarina" = 42,
                           "Rio Grande do Sul" = 43, "Mato Grosso do Sul" = 50, "Mato Grosso" = 51, "Goiás" = 52,
                           "Distrito Federal" = 53, "Tocantins" = 17), .before=uf,
         #Transofrmando em factor variáveis desejadas
         ano = ano |> as_factor(),
         uf = uf |> as_factor() ) -> pop_pnadc

#Join homicídios e população.  
left_join(x = pop_pnadc, y = homic , by = join_by("ano", "cod_ibge" == "cod_uf_resd", "uf" == "def_uf_resd" ) ) |>
  #Colocando zeros nas UFs com zeros homicídios.
  mutate(homicidio = homicidio |> replace_na(0) ) |>
  #O código da UF não é mais necessário
  select(!c(cod_ibge) ) -> base
rm(homic,pop_pnadc)

#Acrescentando total Brasil e criando taxas
base %>%
  bind_rows(. |>
              summarise(uf="Brasil" |> as.factor(),
                        pop_nao_indgena = sum(pop_nao_indgena),
                        homicidio = sum(homicidio), .by=ano) ) |> 
  #Taxa de homicídio. Padrão Atlas. A taxa somente com uma casa decimal.
  mutate(
    tx_homic_nao_indigena = format(round((homicidio/pop_nao_indgena)*100000,digits = 1) ) |> as.double() ) -> base

#Tabela formato wide do número de homicídios de indígenas
base |> select(ano,uf,homicidio) |>
  pivot_wider(names_from = ano, values_from = homicidio, values_fill = 0) %>%
  
  #Variações
  mutate(
    #Anual
    "{names(.)[ncol(.)-1]} a {names(.)[ncol(.)]}" := 
      format(round((.[[ncol(.)]] - .[[ncol(.)-1]]) / .[[ncol(.)-1]] * 100, 1), decimal.mark = ","), 
    
    #Cinco anos
    "{names(.)[7]} a {names(.)[ncol(.)]} " := 
      format(round((.[[ncol(.)]] - .[[7]]) / .[[7]] * 100, 1), decimal.mark = ","),
    
    #Dez anos 
    "{names(.)[2]} a {names(.)[ncol(.)]}" := 
      format(round((.[[ncol(.)]] - .[[2]]) / .[[2]] * 100, 1), decimal.mark = ",") )  |>
  
  #Ordenando a linha da tabela seguindo o padrão Atlas.
  slice(match(c("Brasil", "Acre", "Alagoas", "Amapá", "Amazonas", "Bahia","Ceará","Distrito Federal","Espírito Santo","Goiás",
                "Maranhão","Mato Grosso","Mato Grosso do Sul","Minas Gerais","Pará","Paraíba","Paraná","Pernambuco","Piauí",
                "Rio de Janeiro","Rio Grande do Norte","Rio Grande do Sul","Rondônia","Roraima","Santa Catarina","São Paulo",
                "Sergipe","Tocantins"),uf) ) |>
  # Converte as colunas numéricas para caracteres e substitui pontos por vírgulas.
  #Assim fica mais fácil converter para numérico no excel.
  mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ","))) %>%
  #Nota de rodapé
  add_row(
    uf = "Fonte: MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de homicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X85-Y09 e Y35 - Y36, ou seja, óbitos causados por agressão, intervenção legal e operações de guerra. O número de não indígenas foi obtido pela soma de brancos, amarelos e pretos e pardos.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Número de homicídios de não indígenas, por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x = _ , "base/indio/base/n_homicidio_nao_indigena_uf_br.xlsx")


#Tabela formato wide da taxa de homicídios de não indígenas.
base |> select(ano, def_uf_resd = uf, tx_homic_nao_indigena) |>
  pivot_wider(names_from = ano, values_from = tx_homic_nao_indigena, values_fill = 0) %>%
  #Variações
  mutate(
    #Anual
    "{names(.)[ncol(.)-1]} a {names(.)[ncol(.)]}" := 
      format(round((.[[ncol(.)]] - .[[ncol(.)-1]]) / .[[ncol(.)-1]] * 100, 1), decimal.mark = ","), 
    
    #Cinco anos
    "{names(.)[7]} a {names(.)[ncol(.)]} " := 
      format(round((.[[ncol(.)]] - .[[7]]) / .[[7]] * 100, 1), decimal.mark = ","),
    
    #Dez anos 
    "{names(.)[2]} a {names(.)[ncol(.)]}" := 
      format(round((.[[ncol(.)]] - .[[2]]) / .[[2]] * 100, 1), decimal.mark = ",") )  |>
  
  #Ordenando a linha da tabela seguindo o padrão Atlas.
  slice(match(c("Brasil", "Acre", "Alagoas", "Amapá", "Amazonas", "Bahia","Ceará","Distrito Federal","Espírito Santo","Goiás",
                "Maranhão","Mato Grosso","Mato Grosso do Sul","Minas Gerais","Pará","Paraíba","Paraná","Pernambuco","Piauí",
                "Rio de Janeiro","Rio Grande do Norte","Rio Grande do Sul","Rondônia","Roraima","Santa Catarina","São Paulo",
                "Sergipe","Tocantins"),def_uf_resd) ) |>
  # Converte as colunas numéricas para caracteres e substitui pontos por vírgulas.
  #Assim fica mais fácil converter para numérico no excel.
  mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ","))) %>%
  add_row(
    def_uf_resd = "Fonte: IBGE - Pesquisa Nacional por Amostra de Domicílios Contínua (PNADc) e MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de homicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X85-Y09 e Y35 - Y36, ou seja, óbitos causados por agressão, intervenção legal e operações de guerra.O número de não indígenas foi obtido pela soma de brancos, amarelos e pretos e pardos.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Taxa de homicídios de não indígenas, por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x= _ , "base/indio/base/tx_homicidio_nao_indigena_uf_br.xlsx") 
rm(list = ls())


# Taxa Nacional (sem indígenas) x Taxa Indígenas --------------------------
library(tidyverse)
library(janitor)

#Pasta raiz
here::i_am("Rotinas/Indigena/sim_secao_indigena_atlas_2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2);gc()

#Contagem de homicídios registrados exceto indígenas, por ano e UF
sim_doext |> 
  
  #Filtro das intenções de interesse.
  filter(intencao_homic == "Homicídio" & def_racacor %in% c("Amarela", "Branca", "Parda" , "Preta") ) |> 
  
  #Poderia adcionar total brasil. Mas precisa adicionar brasil na pop. Vou acrescentar Brasil após juntas as bases.
  count(ano, cod_uf_resd, def_uf_resd, name = "homicidio") |>
  #SIm duckdb
  mutate(cod_uf_resd = cod_uf_resd |> as.integer() ) |>
  
  #Join da contagem de homicídios registrados indígenas.
  left_join(x = _, y = sim_doext |> 
              
              #Filtro das intenções de interesse.
              filter(intencao_homic == "Homicídio" & def_racacor == "Indigena") |> 
              
              #Cotagem de homicídios indígenas
              count(ano, cod_uf_resd, def_uf_resd, name = "homicidio_ind") |>
              
              mutate(cod_uf_resd = cod_uf_resd |> as.integer() ),
            
            #Join de homicídio indígena e geral sem indígena
            by = join_by("ano", "cod_uf_resd", "def_uf_resd") ) |>
  #Preenchimento de zeros em UFs sem homicídios de indígenas 
  mutate(homicidio_ind = homicidio_ind |> replace_na(0) ) -> homic


##Importando população de negros.
#Caminho do excel com pnadc
excel_pnadc <- paste0(dirname(getwd()),"/bases/populacao/PNADc/Pop_Geral_UFs_PNADc.xlsx")

#Importação e empilhando os últimos dez anos da PNADc
pop_pnadc <- map_dfr(
  #Tail informa que desejamos os últimos dez anos da pnadc
  .x = tail(readxl::excel_sheets(excel_pnadc), 11),
  
  ~ readxl::read_excel(path = excel_pnadc, sheet = .x) ) |>
  
  #Selecionando população de interesse
  select(uf = UF, ano, pop = Pop, pop_indg = "Pop.Indígena") |>
  
  #Redução da pop geral da pop indígena
  mutate(pop = pop - pop_indg)
rm(excel_pnadc)

#Tratamento base com população PNADc
pop_pnadc |> 
  #Excluindo as regiões. Não utilizado
  filter(!(uf %in% c("Norte","Centro Oeste","Nordeste","Sudeste","Sul") ) ) |>
  #Incluindo código das UFs
  mutate(cod_ibge = recode(uf, "Rondônia" = 11,"Acre" = 12, "Amazonas" = 13, "Roraima" = 14, "Pará" = 15, "Amapá" = 16,
                           "Maranhão" = 21, "Piauí" = 22, "Ceará" = 23, "Rio Grande do Norte" = 24, "Paraíba" = 25, 
                           "Pernambuco" = 26, "Alagoas" = 27, "Sergipe" = 28, "Bahia" = 29, "Minas Gerais" = 31,
                           "Espírito Santo" = 32, "Rio de Janeiro" = 33, "São Paulo" = 35, "Paraná" = 41, "Santa Catarina" = 42,
                           "Rio Grande do Sul" = 43, "Mato Grosso do Sul" = 50, "Mato Grosso" = 51, "Goiás" = 52,
                           "Distrito Federal" = 53, "Tocantins" = 17), .before=uf,
         #Transofrmando em factor variáveis desejadas
         ano = ano |> as_factor(),
         uf = uf |> as_factor() ) -> pop_pnadc

#Join homicídios e população.  
left_join(x = pop_pnadc, y = homic ,
          by = join_by("ano", "cod_ibge" == "cod_uf_resd", "uf" == "def_uf_resd" ) ) |>
  #O código da UF não é mais necessário
  select(!c(cod_ibge) ) -> base
rm(homic,pop_pnadc)

#Acrescentando total Brasil e criando taxas
base %>%
  bind_rows(. |>
              summarise(uf="Brasil" |> as.factor(),
                        pop = sum(pop), 
                        pop_indg = sum(pop_indg),
                        homicidio = sum(homicidio), 
                        homicidio_ind = sum(homicidio_ind), .by=ano) ) |> 
  #Taxa de homicídio. Padrão Atlas. A taxa somente com uma casa decimal.
  mutate(
    tx_homic = format(round((homicidio/pop)*100000,digits = 1) ) |> as.double(), 
    tx_homic_indg = format(round((homicidio_ind/pop_indg)*100000,digits = 1) ) |> as.double() ) -> base


#Gráfico Taxa de homicídios indígenas e taxa Brasil excluindo indígenas.
base |> 
  filter(uf == "Brasil") |> select(ano, "Tx. H. Geral" = tx_homic, "Tx. H.  Indígena" = tx_homic_indg) |>
  pivot_longer(cols = !c(ano), names_to = "taxas", values_to = "value") |>
  #Transforma ano_not em date. Será utilizado no eixo
  mutate(ano = ano |> fct_drop() |> as.character() |> as.numeric(),
         ano = make_date(ano) ) |> 
  
  ggplot() + 
  #Linha  
  geom_line(aes(x = ano, y = value, color = taxas, group = taxas), linewidth = 1) + 
  geom_point(aes(x = ano, y = value, color = taxas) ) + 
  #Label dos valores das taxas 
  ggrepel::geom_text_repel(aes(x = ano, y = value, label = value, color = taxas), size = 4, show.legend = FALSE) +
  #Label do eixo x como 1 year
  scale_x_date(breaks = scales::breaks_width("1 year"), labels = scales::label_date("'%y") ) +
  scale_y_continuous(breaks = seq(0,60,5) ) +
  guides(color = guide_legend(position = "inside", nrow = 1) ) +
  theme(legend.position.inside = c(0.6, 0.90),
        axis.text.x=element_text(size=8), axis.text.y=element_text(size=8),
        axis.title.x=element_text(size=8), axis.title.y=element_text(size=10),
        legend.text = element_text(size = 12),
        legend.key = element_rect(fill = "transparent", colour = NA),
        legend.background = element_rect(fill = "transparent", colour = NA) ) + 
  labs(x="", y = "Taxas de Homicídio", color = "")
ggsave(filename ="Figuras/tx_homic_geralxindg.bmp",width = 8,height = 5,device='bmp', dpi=150)

rm(list = ls() )


# Suicídio Indígena -------------------------------------------------------
#Pasta raiz
here::i_am("Rotinas/Indigena/sim_secao_indigena_atlas_2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2);gc()

#Contagem de suicídios registrados, por ano e UF
sim_doext |> 
  
  #Filtro das intenções de interesse.
  filter(intencao_homic == "Suicídio" & def_racacor %in% c("Indigena") ) |>
  
  #Poderia adcionar total brasil. Mas precisa adicionar brasil na pop. Vou acrescentar Brasil após juntas as bases.
  count(ano, cod_uf_resd, def_uf_resd, name = "suic") |>
  #SIM duckdb
  mutate(cod_uf_resd = cod_uf_resd |> as.integer() ) -> suic


##Importando população de indígenas
#Caminho do excel com pnadc
excel_pnadc <- paste0(dirname(getwd()),"/bases/populacao/PNADc/Pop_Geral_UFs_PNADc.xlsx")

#Importação e empilhando os últimos dez anos da PNADc
pop_pnadc <- map_dfr(
  #Tail informa que desejamos os últimos dez anos da pnadc
  .x = tail(readxl::excel_sheets(excel_pnadc), 11),
  
  ~ readxl::read_excel(path = excel_pnadc, sheet = .x) ) |>
  
  #Selecionando população indígena
  select(uf = UF,ano, pop = Pop.Indígena)
rm(excel_pnadc)

#Tratamento base com população PNADc
pop_pnadc |> 
  #Excluindo as regiões. Não utilizado
  filter(!(uf %in% c("Norte","Centro Oeste","Nordeste","Sudeste","Sul"))) |>
  #Incluindo código das UFs
  mutate(cod_ibge = recode(uf, "Rondônia" = 11,"Acre" = 12, "Amazonas" = 13, "Roraima" = 14, "Pará" = 15, "Amapá" = 16,
                           "Maranhão" = 21, "Piauí" = 22, "Ceará" = 23, "Rio Grande do Norte" = 24, "Paraíba" = 25, 
                           "Pernambuco" = 26, "Alagoas" = 27, "Sergipe" = 28, "Bahia" = 29, "Minas Gerais" = 31,
                           "Espírito Santo" = 32, "Rio de Janeiro" = 33, "São Paulo" = 35, "Paraná" = 41, "Santa Catarina" = 42,
                           "Rio Grande do Sul" = 43, "Mato Grosso do Sul" = 50, "Mato Grosso" = 51, "Goiás" = 52,
                           "Distrito Federal" = 53, "Tocantins" = 17), .before=uf,
         #Transofrmando em factor variáveis desejadas
         ano = ano |> as_factor(),
         uf = uf |> as_factor() ) -> pop_pnadc

#Join homicídios e população. 
#Fiz o full, pois algumas UFs apresentam contagem de suicídio zero e não aparecem no count.
full_join(x = suic, y = pop_pnadc, by = join_by("ano","cod_uf_resd" == "cod_ibge","def_uf_resd" == "uf") ) |>
  #O código da UF não é mais necessário
  select(!c(cod_uf_resd) ) |> 
  #Colocando zero nas UFs sem suicídio indígena no ano
  mutate(suic = replace_na(suic,0) ) -> base
rm(suic,pop_pnadc)

#Acrescentando total Brasil e criando taxas
base %>%
  bind_rows(. |>
              summarise(def_uf_resd="Brasil" |> as.factor(),
                        pop = sum(pop),
                        suic = sum(suic), .by=ano) ) |> 
  #Taxa de suicídio de indígenas Padrão Atlas. A taxa somente com uma casa decimal.
  mutate(tx_suic = format(round((suic/pop)*100000,digits = 1) ) |> as.double() ) -> base

#Tabela formato wide do número de homicídios de não negros
base |> select(ano,def_uf_resd,suic) |>
  pivot_wider(names_from = ano, values_from = suic, values_fill = 0) %>%
  #Variações
  mutate(
    #Anual
    "{names(.)[ncol(.)-1]} a {names(.)[ncol(.)]}" := 
      format(round((.[[ncol(.)]] - .[[ncol(.)-1]]) / .[[ncol(.)-1]] * 100, 1), decimal.mark = ","), 
    
    #Cinco anos
    "{names(.)[7]} a {names(.)[ncol(.)]} " := 
      format(round((.[[ncol(.)]] - .[[7]]) / .[[7]] * 100, 1), decimal.mark = ","),
    
    #Dez anos 
    "{names(.)[2]} a {names(.)[ncol(.)]}" := 
      format(round((.[[ncol(.)]] - .[[2]]) / .[[2]] * 100, 1), decimal.mark = ",") )  |>
  
  #Ordenando a linha da tabela seguindo o padrão Atlas.
  slice(match(c("Brasil", "Acre", "Alagoas", "Amapá", "Amazonas", "Bahia","Ceará","Distrito Federal","Espírito Santo","Goiás",
                "Maranhão","Mato Grosso","Mato Grosso do Sul","Minas Gerais","Pará","Paraíba","Paraná","Pernambuco","Piauí",
                "Rio de Janeiro","Rio Grande do Norte","Rio Grande do Sul","Rondônia","Roraima","Santa Catarina","São Paulo",
                "Sergipe","Tocantins"),def_uf_resd) ) |>
  # Converte as colunas numéricas para caracteres e substitui pontos por vírgulas.
  #Assim fica mais fácil converter para numérico no excel.
  mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ","))) %>%
  #Nota de rodapé
  add_row(
    def_uf_resd = "Fonte: MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de suicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X60-X84, ou seja, lesões autoprovocadas voluntariamente.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Suicídio de indígenas, por UF {min(year)}–{max(year)}") ) |> 
  #Exportando tabela.
  rio::export(x = _ ,"base/indio/base/n_ind_suic_uf_br.xlsx")


#Tabela formato wide da taxa de suicídios de indígenas
base |> select(ano, def_uf_resd, tx_suic) |>
  pivot_wider(names_from = ano, values_from = tx_suic, values_fill = 0) %>%
  #Variações
  mutate(
    #Anual
    "{names(.)[ncol(.)-1]} a {names(.)[ncol(.)]}" := 
      format(round((.[[ncol(.)]] - .[[ncol(.)-1]]) / .[[ncol(.)-1]] * 100, 1), decimal.mark = ","), 
    
    #Cinco anos
    "{names(.)[7]} a {names(.)[ncol(.)]} " := 
      format(round((.[[ncol(.)]] - .[[7]]) / .[[7]] * 100, 1), decimal.mark = ","),
    
    #Dez anos 
    "{names(.)[2]} a {names(.)[ncol(.)]}" := 
      format(round((.[[ncol(.)]] - .[[2]]) / .[[2]] * 100, 1), decimal.mark = ",") )  |>
  
  #Ordenando a linha da tabela seguindo o padrão Atlas.
  slice(match(c("Brasil", "Acre", "Alagoas", "Amapá", "Amazonas", "Bahia","Ceará","Distrito Federal","Espírito Santo","Goiás",
                "Maranhão","Mato Grosso","Mato Grosso do Sul","Minas Gerais","Pará","Paraíba","Paraná","Pernambuco","Piauí",
                "Rio de Janeiro","Rio Grande do Norte","Rio Grande do Sul","Rondônia","Roraima","Santa Catarina","São Paulo",
                "Sergipe","Tocantins"),def_uf_resd) ) |>
  # Converte as colunas numéricas para caracteres e substitui pontos por vírgulas.
  #Assim fica mais fácil converter para numérico no excel.
  mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ","))) %>%
  #Nota de rodapé
  add_row(
    def_uf_resd = "Fonte: IBGE - Pesquisa Nacional por Amostra de Domicílios Contínua (PNADc) e MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de suicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X60-X84, ou seja, lesões autoprovocadas voluntariamente.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Taxa de suicídio de indígenas, por UF {min(year)}–{max(year)}") ) |> 
  #Exportando tabela.
  rio::export(x= _ ,"base/indio/base/tx_ind_suic_uf_br.xlsx")


rm(list = ls())


# Suicídio indígena e não indígenas -----------------------------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Indigena/sim_secao_indigena_atlas_2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2);gc()


#Contagem de suicídios registrados indígenas, por ano
sim_doext |> 
  #Filtro das intenções de interesse.
  filter(intencao_homic == "Suicídio" & def_racacor == "Indigena") |>
  #Contagem de suicídio de indígena
  count(ano, name = "ind_suic") -> suic_ind

#Contagem de suicídios de Brancos, Pardos, Pretos e Amarelos, por ano
sim_doext |> 
  #Filtro das intenções de interesse.
  filter(intencao_homic == "Suicídio" & def_racacor %in% c("Parda","Branca","Preta","Amarela") ) |>
  #Contagem de suicídio de indígena
  count(ano, name = "br_suic") -> suic_br

#Join suicídio Brasil e Suicídio Indígena
left_join(x = suic_ind, y = suic_br, by = join_by("ano") ) -> suic
rm(suic_br,suic_ind)


##Importando população de indígenas e geral
#Caminho do excel com pnadc
excel_pnadc <- paste0(dirname(getwd()),"/bases/populacao/PNADc/Pop_Geral_UFs_PNADc.xlsx")

#Importação e empilhando os últimos dez anos da PNADc
pop_pnadc <- map_dfr(
  #Tail informa que desejamos os últimos dez anos da pnadc
  .x = tail(readxl::excel_sheets(excel_pnadc), 11),
  
  ~ readxl::read_excel(path = excel_pnadc, sheet = .x) ) |>
  
  #Criando população de interesse
  mutate(pop_geral = Pop.Branca + Pop.Preta + Pop.Amarela + Pop.Parda) |>
  
  #Selecionando população indígena
  select(uf = UF, ano,
         pop_ind = Pop.Indígena,
         pop_geral) |>
  
  #Excluindo as regiões. Não utilizado
  filter(!(uf %in% c("Norte","Centro Oeste","Nordeste","Sudeste","Sul") ) ) |>
  #Total Brasil da pop geral e pop indígena 
  summarise(pop_geral = sum(pop_geral),
            pop_ind = sum(pop_ind), .by = ano) |>
  mutate(ano = ano |> as_factor() )
rm(excel_pnadc)


#Join de suicídio e população
left_join(x = pop_pnadc, y = suic, by = join_by("ano") ) |>
  #Taxa de suicídio de indígenas Padrão Atlas. A taxa somente com uma casa decimal.
  mutate(tx_suic_br = format(round((br_suic/pop_geral)*100000,digits = 1) ) |> as.double(),
         
         tx_suic_ind = format(round((ind_suic/pop_ind)*100000,digits = 1) ) |> as.double() ) |>
  #Mantém séries de intersse
  select(ano, br_suic, ind_suic, tx_suic_br, tx_suic_ind) |>
  rio::export(x = _, "base/indio/base/suicído_geral e indígena.xlsx")

rm(list = ls())





# Homicídios em Terras Indígenas --------------------------------------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Indigena/sim_secao_indigena_atlas_2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
year <- 2022;gc()


#População Censo 2022
pop <- readxl::read_excel( here::here("base/indio/pop_ind_TI_ 9718.xlsx"), 
                    sheet = "Planilha1" ) |>
  mutate(cod_uf = str_sub(cod_ibge, start = 1,end = 2) ) |> 
  relocate(cod_uf, .after = cod_ibge) |>
  summarise(pop_indg = sum(pop_indg),
            pop_geral = sum(pop_geral), .by = cod_uf)


#Taxa de homicídio não indígena e indígena (Censo 2022)
sim_doext |>
  #Mantém somente homicídio e ano do censo 2022
  filter(ano == year & intencao_homic == "Homicídio" & 
        #Exclusão de racacor não utilizada   
        !def_racacor %in% c("Missing","Ignorado") ) |> 
  #Raça\cor Não Indígena
  mutate(def_racacor = 
           replace_values(x = def_racacor,
          c("Branca", "Parda", "Preta", "Amarela") ~ "nao_indg",
           "Indigena" ~ "indg") ) |>
  #Contagem de Homicídios
  count(def_uf_resd,cod_uf_resd, def_racacor, name = "n_homic") |>
  #Formato wide dos homicídios por racacor
  pivot_wider(id_cols = c(def_uf_resd, cod_uf_resd),
              names_from = def_racacor,
              values_from = n_homic, 
              #Prefixo das colunas criadas identificando homicídios
              names_prefix = "homic_",
              #Rondônia tem zero homicídio, estou preenchendo o NA.
              values_fill = 0) |> 
  #Join com a base de população do censo 2022
  left_join(x = _, 
            y = pop, join_by(cod_uf_resd == cod_uf) ) %>% 
    #Acrescentando total Brasil e taxas
  bind_rows(. |> 
              summarise(def_uf_resd = "Brasil",
                        cod_uf_resd = "1",
                        homic_indg = sum(homic_indg), 
                        homic_nao_indg = sum(homic_nao_indg),
                        pop_indg = sum(pop_indg),
                        pop_geral = sum(pop_geral) ) ) |>
  
  #Taxa de homicídio. Padrão Atlas. A taxa somente com uma casa decimal.
  mutate(tx_homic_indg = format(round((homic_indg/pop_indg)*100000,digits = 1) ) |> as.double(),
         tx_homic_nao_indg = format(round((homic_nao_indg/pop_geral)*100000,digits = 1) ) |> as.double() ) |>
  #Mantém colunas de interesse
  select(def_uf_resd, cod_uf_resd, tx_homic_indg, tx_homic_nao_indg) -> base_geral
rm(pop)
#Fiz as taxas não indígena e indígena. 
#Agora vou fazer a taxa considerando os municípios com terra indígena e sem terra indígena

#População Censo 2022
pop <- readxl::read_excel( here::here("base/indio/pop_ind_TI_ 9718.xlsx"), 
                           sheet = "Planilha1" ) |>
  mutate(cod_uf = str_sub(cod_ibge, start = 1,end = 2),  
  #Quero Municípios com e sem terra indígena.
  #População positiva em terra indígena, então terra indígena
  ti = case_when(pop_geral_ti > 0 ~ "ti", .default = "nao_ti") ) |>
  #População indígena em terra indígena
  select(cod_uf, cod_ibge, pop_indg, ti)


#Taxa de homicídio indígena considerando municípios com e sem TI
sim_doext |>
  #Mantém somente homicídio e ano do censo 2022
  filter(ano == year & intencao_homic == "Homicídio" & 
           #Exclusão de racacor não utilizada   
           def_racacor == "Indigena") |> 

  #Contagem de Homicídios
  count(def_uf_resd, codmunresd, name = "n_homic")  |>
  #Dois homicídios ocorreram em municípios de residência ignorados.
  #Portanto após o join vão faltar dois homicídios.
  #Join com a base de populações
  right_join(x =_, 
             y = pop, join_by(codmunresd == cod_ibge) ) |>
  #Exclusão dos municípios sem homicídio de indígena.
  drop_na() |>
  #Agregação estadual
  summarise(n_homic = sum(n_homic),
            pop_indg = sum(pop_indg), .by = c(def_uf_resd, ti) ) %>%
  
  #Adicionar a base Brasil
  bind_rows(. |>
              summarise(def_uf_resd = "Brasil",
                        n_homic = sum(n_homic),
                        pop_indg = sum(pop_indg), .by = c(ti) ) ) |>
  #Taxa de homicídio de indígenas no Padrão Atlas. Somente com uma casa decimal.
  mutate(tx_homic = format(round((n_homic/pop_indg)*100000,digits = 1) ) |> as.double() ) |>
  #Formato wide
  pivot_wider(id_cols = c(def_uf_resd), 
              names_from = ti,
              values_from = tx_homic, names_prefix = "tx_homic_",
              values_fill = 0) |> 
  #Join da base geral
  full_join(x = base_geral, 
             y = _, by = join_by(def_uf_resd) ) |>
  
  #Ordenando a linha da tabela seguindo o padrão Atlas.
  slice(match(c("Brasil", "Acre", "Alagoas", "Amapá", "Amazonas", "Bahia","Ceará","Distrito Federal","Espírito Santo","Goiás",
                "Maranhão","Mato Grosso","Mato Grosso do Sul","Minas Gerais","Pará","Paraíba","Paraná","Pernambuco","Piauí",
                "Rio de Janeiro","Rio Grande do Norte","Rio Grande do Sul","Rondônia","Roraima","Santa Catarina","São Paulo",
                "Sergipe","Tocantins"),def_uf_resd) ) |>
  #Exportando tabela
  rio::export(x = _, "base/indio/base/homic_terra_indigena.xlsx" )
  
  
  
  


taxa de homicídios de indígenas por UF, considerando municípios com territórios indígenas;
taxa de homicídio de indígenas por UF, considerando municípios sem territórios indígenas