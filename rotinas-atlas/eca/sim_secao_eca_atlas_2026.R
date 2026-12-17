
# Homicídios de Jovens ------------------------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/eca/sim_secao_eca_atlas_2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)

#Contagem de homicídios registrados, por ano e UF
sim_doext |> 
  #Filtro das intenções de interesse.
  filter(intencao_homic == "Homicídio" & idade %in% c(15:29) ) |>
  #Poderia adcionar total brasil. Mas precisa adicionar brasil na pop. Vou acrescentar brasil ao juntas as bases.
  count(ano, cod_uf_resd, def_uf_resd, name = "homicidio") |>
  #Base sim extraida de arquivo duckdb
  mutate(cod_uf_resd = cod_uf_resd |> as.double() ) -> homic

##Importando população.
#Caminho do excel com pnadc
excel_pnadc <- paste0(dirname(getwd()),"/bases/populacao/Pop_Jovens_UFs_PNADc.xlsx") 

#Importação e empilhando os últimos dez anos da PNADc
pop_pnadc <- map_dfr(
  #Tail informa que desejamos os últimos dez anos da pnadc
  .x = tail(readxl::excel_sheets(excel_pnadc), 11),
  
  ~ readxl::read_excel(path = excel_pnadc, sheet = .x) ) |>
  
  #Selecionando população geral
  select(UF,ano,Pop)
rm(excel_pnadc)

#Tratamento base com população PNADc
pop_pnadc |> rename(uf = UF) |>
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
left_join(x = homic, y = pop_pnadc, by = join_by("ano","cod_uf_resd" == "cod_ibge","def_uf_resd" == "uf") ) |>
  #O código da UF não é mais necessário
  select(!c(cod_uf_resd) ) -> base
rm(homic,pop_pnadc)

#Acrescentando total Brasil e criando taxas
base %>%
  bind_rows(. |>
              summarise(def_uf_resd="Brasil" |> as.factor(),
                        Pop = sum(Pop),
                        homicidio = sum(homicidio), .by=ano) ) |>
  #Taxa de homicídio. Padrão Atlas. A taxa somente com uma casa decimal.
  mutate(tx_homic = format(round((homicidio/Pop)*100000,digits = 1) ) |> as.double() ) -> base


#Tabela formato wide do número de homicídios de jovens.
base |> select(ano,def_uf_resd, homicidio) |>
  pivot_wider(names_from = ano, values_from =  homicidio) %>%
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
      format(round((.[[ncol(.)]] - .[[2]]) / .[[2]] * 100, 1), decimal.mark = ",") ) |>
  
  #Ordenando a linha da tabela seguindo o padrão Atlas.
  slice(match(c("Brasil", "Acre", "Alagoas", "Amapá", "Amazonas", "Bahia","Ceará","Distrito Federal","Espírito Santo","Goiás",
                "Maranhão","Mato Grosso","Mato Grosso do Sul","Minas Gerais","Pará","Paraíba","Paraná","Pernambuco","Piauí",
                "Rio de Janeiro","Rio Grande do Norte","Rio Grande do Sul","Rondônia","Roraima","Santa Catarina","São Paulo",
                "Sergipe","Tocantins"),def_uf_resd) ) |>
  # Converte as colunas numéricas para caracteres e substitui pontos por vírgulas.
  #Assim fica mais fácil converter para numérico no excel.
  mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ","))) %>%
  #Necessário para colocar o título
  as_tibble() |>
  #Nota de rodapé
  add_row(
    def_uf_resd = "MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade (SIM). Elaboração: Diest/Ipea e FBSP. Nota: O número de homicídios foi obtido pela soma das seguintes CIDs 10: X85-Y09 e Y35 - Y36, ou seja, óbitos causados por agressão, intervenção legal e operações de guerra.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Homicídios de Jovens (15 a 29 anos), por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x= _ ,"base/homic/base/n_homicidio_jovem_uf_br.xlsx")


### Tabela com taxa de homicídios Jovens


#Tabela formato wide do número de homicídios de jovens.
base |> select(ano,def_uf_resd, tx_homic) |>
  pivot_wider(names_from = ano, values_from =  tx_homic) %>%
  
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
    def_uf_resd = "Fonte: IBGE - Pesquisa Nacional por Amostra de Domicílios Contínua (PNADc) e MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade (SIM). Elaboração: Diest/Ipea e FBSP. Nota: O número de homicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X85-Y09 e Y35 - Y36, ou seja, óbitos causados por agressão, intervenção legal e operações de guerra.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Taxa de Homicídios de Jovens (15 a 29 anos), por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x= _ ,"base/homic/base/taxa_homicidio_jovem_uf_br.xlsx")
rm(base)



# Anos Potenciais de vida Perdidos ----------------------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Tabelas Padrão - Atlas 2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)


#Método Romeder e McWhinnie.
sim_doext |> slice_sample(n=1000) |>
  #SIM duckdb
  mutate(idade = idade |> as.integer() ) |>
  
  filter(ano %in% year & idade %in% c(1:69) & !intencao %in% c("Indeterminado") ) |> 
  #Quero o número de homicídios por idade
  group_by(intencao) |>
  count(idade, name = "n") |> 
  #Anos Potenciais de Vida Perdidos (APVP)
  mutate(anos_restantes = 70 - (idade + 0.5),
         apvp = anos_restantes * n) |> 
  #Gráfico em barras apresentando o APVP
  ggplot() +
  geom_col(aes(x=idade,y=apvp, fill = intencao), show.legend = FALSE) +
  facet_wrap(vars(intencao), scales = "free") + 
  scale_x_continuous(breaks = seq(1,69,3) ) + 
  #scale_y_continuous(labels = scales::label_number(scale = 1 / 1e3) ) +
  #Ajuste eixo y
  ggh4x::facetted_pos_scales(y = list(
    intencao == "Homicídio" ~ scale_y_continuous(labels = scales::label_number(scale = 1 / 1e3),
                                                 breaks = seq(0, 1250000, 250000) ), 
    intencao == "Acidente" ~ scale_y_continuous(labels = scales::label_number(scale = 1 / 1e3),
                                                breaks = seq(0,600000,100000) ) )  )  +
  theme(strip.text = element_text(size=10, face="bold"),
        axis.title.y = element_text(size = 10) ) + labs(fill = "", x = "", y = "APVP (Mil anos)")
ggsave(filename = "APVP.bmp", width = 13,height = 8,dpi=200)



#Anos potenciais de vida perdidos - Intencionalidades no mesmo gráfico
sim_doext |> #slice_sample(n=1000) |>
  mutate(intencao = recode(intencao,"h_legal" = "Homicídio")) |>
  filter(ano %in% year & idade %in% c(1:69) & !intencao %in% c("Indeterminado") ) |> droplevels() |>
  #Quero o número de homicídios por idade
  group_by(intencao) |>
  count(idade, name = "n") |> 
  #Anos Potenciais de Vida Perdidos (APVP)
  mutate(anos_restantes = 70 - (idade + 0.5),
         apvp = anos_restantes * n) |> 
  #Gráfico em barras apresentando o APVP
  ggplot() +
  geom_col(aes(x=idade,y=apvp, fill = intencao),alpha=0.5, position="identity") +
  scale_x_continuous(breaks = seq(1,69,2) ) + 
  scale_y_continuous(breaks = seq(0, 1250000, 250000),
                     labels = scales::label_number(scale = 1 / 1e3) ) +
  guides(fill = guide_legend(position = "inside") ) +
  theme(axis.title.y = element_text(size = 14, face = "bold"),
        axis.text.x = element_text(size=10, face = "bold"),
        legend.position.inside = c(0.7, 0.85),legend.direction = "horizontal",
        legend.text = element_text(size = 17, face="bold"),
        legend.background = element_rect(fill = "transparent", colour = NA)) + 
  labs(fill = "", x = "", y = "APVP (Mil anos)")
ggsave(filename = "APVP.bmp", width = 13,height = 8,dpi=200)



#Anos potenciais de vida perdidos - - Polígonos vazados nas outras idades e por instrumento
sim_doext |> #slice_sample(n=1000) |>
  #Sim duckdb 
  mutate(idade = idade |> as.integer() ) |>
  filter(ano %in% year & idade %in% c(0:69) & intencao_homic == "Homicídio" ) |> droplevels() |>
  #Quero o número de homicídios por idade
  group_by(intencao_homic,instrumento) |>
  count(idade, name = "n") |> 
  #Anos Potenciais de Vida Perdidos (APVP)
  mutate(anos_restantes = 70 - (idade + 0.5),
         apvp = anos_restantes * n) |> 
  #Gráfico em barras apresentando o APVP
  ggplot() +
  geom_col(aes(x=idade,y=apvp, fill = instrumento),position="stack") +
  annotate('rect', xmin=30, xmax=70, ymin=0, ymax=Inf, alpha=.7, fill='white') +
  annotate('rect', xmin=-1, xmax=14, ymin=0, ymax=Inf, alpha=.7, fill='white') +
  scale_x_continuous(breaks = seq(0,69,2) ) + 
  scale_y_continuous(breaks = seq(0, 1250000, 250000), 
                     labels = scales::label_number(scale = 1 / 1e3) ) +
  guides(fill = guide_legend(position = "inside", nrow = 4,title.position = "top") ) +
  theme(legend.title = element_text(size = 13, face = "bold"),
        axis.title.y = element_text(size = 12, face = "bold"),
        axis.text.x = element_text(size=9, face = "bold"),
        legend.position.inside = c(0.7, 0.85),legend.direction = "horizontal",
        legend.text = element_text(size = 11.5, face="bold"),
        legend.background = element_rect(fill = "transparent", colour = NA)) + 
  labs(fill = "Instrumento da causa básica do óbito", x = "", y = "APVP (Mil anos)")

ggsave(filename = "base/eca/figura/APVP.bmp", width = 13,height = 10,dpi=250)
ggsave(filename ="base/eca/figura/APVP.eps",width = 15,height = 10,device=cairo_ps, dpi=350)



#Tabelas - APVP por idade
sim_doext |> 
  
  mutate(idade = idade |> as.integer() ) |>
  
  filter(ano %in% year & idade %in% c(15:29) & intencao_homic == "Homicídio") |> droplevels() |>
  #Quero o número de homicídios por idade
  count(idade, name = "n") |> 
  #Anos Potenciais de Vida Perdidos (APVP) - Por idade
  mutate(anos_restantes = 70 - (idade + 0.5),
         apvp = anos_restantes * n) |> 
  #Exportando tabela.
  rio::export(x= _ ,"base/eca/base/apvp_eca.xlsx")


#Tabelas - APVP intencao
sim_doext |> 
  #sim duckdb
  mutate(idade = idade |> as.integer() ) |>
  
  filter(ano %in% year & idade %in% c(0:69)) |> droplevels() |>
  #Quero o número de homicídios por idade
  group_by(intencao) |>
  count(idade, name = "n") |> 
  #Anos Potenciais de Vida Perdidos (APVP) - Por idade
  mutate(anos_restantes = 70 - (idade + 0.5),
         apvp = anos_restantes * n) |> 
  #Valor total de APVP de jovens
  filter(idade %in% c(15:29) ) |>
  #Exportando tabela.
  rio::export(x= _ ,"base/eca/base/apvp_eca_intencao.xlsx")



#Tabelas - APVP instrumento
sim_doext |> 
  
  #Sim duckdb
  mutate(idade = idade |> as.integer() ) |>
  
  filter(ano %in% year & idade %in% c(0:69) & intencao_homic == "Homicídio") |> droplevels() |>
  #Quero o número de homicídios por idade
  group_by(intencao_homic,instrumento) |>
  count(idade, name = "n") |> 
  #Anos Potenciais de Vida Perdidos (APVP) - Por idade
  mutate(anos_restantes = 70 - (idade + 0.5),
         apvp = anos_restantes * n) |> 
  #Valor total de APVP de jovens
  filter(idade %in% c(15:29) ) |> summarise(apvp = sum(apvp) ) |>
  mutate(total = sum(apvp),
         prop = (apvp/total)*100) |>
  #Exportando tabela.
  rio::export(x= _ ,"base/eca/base/apvp_eca_homic_instrumento.xlsx")

# Suicídios de Jovens 10 a 19 anos -----------------------------------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/eca/sim_secao_eca_atlas_2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)

#Contagem de homicídios registrados, por ano e UF
sim_doext |> 
  #Filtro das intenções de interesse.
  filter(intencao_homic == "Suicídio" & idade %in% c(10:19) ) |>
  
  count(ano, cod_uf_resd, def_uf_resd, name = "suicidio") %>%
  
  bind_rows(. |>
              summarise(
                cod_uf_resd = "1",
                def_uf_resd="Brasil",
                suicidio = sum(suicidio), .by=ano) ) -> suic

#Join com a base populacional.
left_join(x = 
            readxl::read_excel("base/pop_10a19.xlsx", 
                               sheet = "Plan1") |>
            pivot_longer(cols = !c(cod_uf_resd,def_uf_resd), names_to = "ano", values_to = "pop")  |>
            
            mutate(cod_uf_resd = cod_uf_resd |> as.character() ) ,y = suic, by = join_by(cod_uf_resd, def_uf_resd, ano) ) |>
  
  #Taxa padrão atlas.
  mutate(tx_suic = format(round((suicidio/pop)*100,digits = 1) ) |> as.double() ) -> base


rm(suic)


#Tabela formato wide do número de suicídios de jovens.
base |> select(ano,def_uf_resd, suicidio) |>
  pivot_wider(names_from = ano, values_from =  suicidio) %>%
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
      format(round((.[[ncol(.)]] - .[[2]]) / .[[2]] * 100, 1), decimal.mark = ",") ) |>
  
  #Ordenando a linha da tabela seguindo o padrão Atlas.
  slice(match(c("Brasil", "Acre", "Alagoas", "Amapá", "Amazonas", "Bahia","Ceará","Distrito Federal","Espírito Santo","Goiás",
                "Maranhão","Mato Grosso","Mato Grosso do Sul","Minas Gerais","Pará","Paraíba","Paraná","Pernambuco","Piauí",
                "Rio de Janeiro","Rio Grande do Norte","Rio Grande do Sul","Rondônia","Roraima","Santa Catarina","São Paulo",
                "Sergipe","Tocantins"),def_uf_resd) ) |>
  # Converte as colunas numéricas para caracteres e substitui pontos por vírgulas.
  #Assim fica mais fácil converter para numérico no excel.
  mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ","))) %>%
  #Necessário para colocar o título
  as_tibble() |>
  #Nota de rodapé
  add_row(
    def_uf_resd = "Fonte: MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de suicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X60-X84, ou seja, lesões autoprovocadas voluntariamente. O número de óbitos foi obtido pela soma de indivíduos de 10 a 19 anos de idade.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Suicídios de Jovens (10 a 29 anos), por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x= _ ,"base/eca/base/suic/n_suicdio_jovem_uf_br.xlsx")


### Tabela com taxa de homicídios Jovens


#Tabela formato wide do número de homicídios de jovens.
base |> select(ano,def_uf_resd, tx_suic) |>
  pivot_wider(names_from = ano, values_from =  tx_suic) %>%
  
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
    def_uf_resd = "Fonte: IBGE - Pesquisa Nacional por Amostra de Domicílios Contínua (PNADc) e MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de suicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X60-X84, ou seja, lesões autoprovocadas voluntariamente. O número de óbitos e da população foi obtido pela soma de indivíduos de 10 a 19 anos de idade.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Taxa de Suicídios de Jovens (10 a 29 anos), por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x= _ ,"base/eca/base/suic/tx_suicd_jovem_uf_br.xlsx")
rm(base)


# Suicídio Jovens 10 a 19 anos, por sexo ----------------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/eca/sim_secao_eca_atlas_2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)

#Contagem de suicídios registrados, por ano sexo e UF
sim_doext |> 
  #Filtro das intenções de interesse.
  filter(intencao_homic == "Suicídio" & idade %in% c(10:19) ) |>
  count(ano, def_sexo, cod_uf_resd, def_uf_resd, name = "n_suic") |> 
  #Pode acontecer de a UF não registrar suicídio de jovens. É necessário adicionar as UFs zeradas
  complete(
    ano,
    def_sexo,
    nesting(cod_uf_resd, def_uf_resd),
    fill = list(n_suic = 0) ) |>
  
  #SIM duckdb
  mutate(cod_uf_resd = cod_uf_resd |> as.integer() ) -> suic
 
#Importando população.
#Caminho do excel com pnadc
excel_pnadc <- paste0(dirname(getwd()),"/bases/populacao/PNADc/Jovens/Pop_10a19_UFs_PNADc.xlsx") 

#Importação e empilhando os últimos dez anos da PNADc
pop_pnadc <- map_dfr(
  #Tail informa que desejamos os últimos dez anos da pnadc
  .x = tail(readxl::excel_sheets(excel_pnadc), 11),
  
  ~ readxl::read_excel(path = excel_pnadc, sheet = .x) ) |>
  
  #Selecionando população de interesse
  select(UF,ano,Homem = PoP.Homem, Mulher = PoP.Mulher) |>

  pivot_longer(cols = c(Homem, Mulher),
               names_to = "def_sexo", values_to = "pop_value") |>
#Tratamento base com população PNADc
  rename(uf = UF) |>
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
         uf = uf |> as_factor() )  
rm(excel_pnadc)

#Join base suicídio e população 10 a 19
left_join(x = suic, 
          y = pop_pnadc, by = join_by("ano","def_sexo", "def_uf_resd" == "uf",
                                      "cod_uf_resd" == "cod_ibge") ) |>
  #O código da UF não é mais necessário
  select(!c(cod_uf_resd) ) -> base
rm(suic,pop_pnadc)

#Acrescentando total Brasil e criando taxas
base %>%
  bind_rows(. |>
              summarise(def_uf_resd="Brasil" |> as.factor(),
                        pop_value = sum(pop_value),
                        n_suic = sum(n_suic), .by= c(ano, def_sexo) ) ) |>
  #Taxa de suicídio. Padrão Atlas. A taxa somente com uma casa decimal.
  mutate(tx_suic = format(round((n_suic/pop_value)*100000,digits = 1) ) |> as.double() ) -> base


#Tabela formato wide do número de suicídios de jovens.
for(sexo in c("Homem","Mulher") ) {
  
  #Tabela formato wide do número de suicídios de jovens.
  base |> 
    
    filter(def_sexo == sexo) |>
    
    select(ano, def_uf_resd, n_suic) |>
    
    pivot_wider(names_from = ano, values_from =  n_suic) %>%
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
        format(round((.[[ncol(.)]] - .[[2]]) / .[[2]] * 100, 1), decimal.mark = ",") ) |>
    
    #Ordenando a linha da tabela seguindo o padrão Atlas.
    slice(match(c("Brasil", "Acre", "Alagoas", "Amapá", "Amazonas", "Bahia","Ceará","Distrito Federal","Espírito Santo","Goiás",
                  "Maranhão","Mato Grosso","Mato Grosso do Sul","Minas Gerais","Pará","Paraíba","Paraná","Pernambuco","Piauí",
                  "Rio de Janeiro","Rio Grande do Norte","Rio Grande do Sul","Rondônia","Roraima","Santa Catarina","São Paulo",
                  "Sergipe","Tocantins"),def_uf_resd) ) |>
    # Converte as colunas numéricas para caracteres e substitui pontos por vírgulas.
    #Assim fica mais fácil converter para numérico no excel.
    mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ","))) %>%
    #Necessário para colocar o título
    #as_tibble() |>
    #Nota de rodapé
    add_row(
      def_uf_resd = "Fonte: MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de suicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X60-X84, ou seja, lesões autoprovocadas voluntariamente. O número de óbitos foi obtido pela soma de indivíduos de 10 a 19 anos de idade.") |>
    #Título da Tabela
    adorn_title(placement = "top", row_name = "",
                col_name = glue::glue("Suicídios de {sexo} Jovens (10 a 29 anos), por UF {min(year)}–{max(year)}") ) |>
    #Exportando tabela.
    rio::export(x= _ , glue::glue("base/eca/base/suic/n_suicdio_10a19_{sexo}_uf_br.xlsx") )
  
}; rm(sexo)


### Tabela com taxa de suicídios de Jovens 10 a 19, por sexo
for(sexo in c("Homem","Mulher") ) {

base |> 
  
  filter(def_sexo == sexo) |> 
    
  select(ano,def_uf_resd, tx_suic) |>  
    
  pivot_wider(names_from = ano, values_from =  tx_suic) %>%
  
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
    def_uf_resd = "Fonte: IBGE - Pesquisa Nacional por Amostra de Domicílios Contínua (PNADc) e MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de suicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X60-X84, ou seja, lesões autoprovocadas voluntariamente. O número de óbitos e da população foi obtido pela soma de indivíduos de 10 a 19 anos de idade.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Taxa de Suicídios {sexo} de Jovens (15 a 29 anos), por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x = _ ,glue::glue("base/eca/base/suic/tx_suicd_10a19_{sexo}_uf_br.xlsx") )
  
};



# Homicídio de Homens Jovens ----------------------------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Tabelas Padrão - Atlas 2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)


#Contagem de homicídios registrados, por ano e UF
sim_doext |> 
  #Filtro das intenções de interesse.
  filter(intencao_homic == "Homicídio" & def_sexo == "Homem" & idade %in% c(15:29) ) |> 
  #Poderia adcionar total brasil. Mas precisa adicionar brasil na pop. Vou acrescentar brasil ao juntas as bases.
  count(ano, cod_uf_resd, def_uf_resd, name = "homicidio") |>
  #Base sim extraida de arquivo duckdb
  mutate(cod_uf_resd = cod_uf_resd |> as.double() ) -> homic

##Importando população.
#Caminho do excel com pnadc de jovens
excel_pnadc <- paste0(dirname(getwd()),"/bases/populacao/Pop_Jovens_UFs_PNADc.xlsx")

#Importação e empilhando os últimos dez anos da PNADc
pop_pnadc <- map_dfr(
  #Tail informa que desejamos os últimos dez anos da pnadc
  .x = tail(readxl::excel_sheets(excel_pnadc), 11),
  
  ~ readxl::read_excel(path = excel_pnadc, sheet = .x) ) |>
  
  #Selecionando população homem jovem
  select(UF,ano,Pop = PoP.Homem)
rm(excel_pnadc)

#Tratamento base com população PNADc
pop_pnadc |> rename(uf = UF) |>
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
left_join(x = homic, y = pop_pnadc, by = join_by("ano","cod_uf_resd" == "cod_ibge","def_uf_resd" == "uf") ) |>
  #O código da UF não é mais necessário
  select(!c(cod_uf_resd) ) -> base
rm(homic,pop_pnadc)

#Acrescentando total Brasil e criando taxas
base %>%
  bind_rows(. |>
              summarise(def_uf_resd="Brasil" |> as.factor(),
                        Pop = sum(Pop),
                        homicidio = sum(homicidio), .by=ano) ) |>
  #Taxa de homicídio. Padrão Atlas. A taxa somente com uma casa decimal.
  mutate(tx_homic = format(round((homicidio/Pop)*100000,digits = 1) ) |> as.double() ) -> base


#Tabela formato wide do número de homicídios de jovens.
base |> select(ano,def_uf_resd, homicidio) |>
  pivot_wider(names_from = ano, values_from =  homicidio) %>%
  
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
    def_uf_resd = "Fonte: MS/SVS/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de homicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X85-Y09 e Y35 - Y36, ou seja, óbitos causados por agressão, intervenção legal e operações de guerra. O número de óbitos foi obtido pela soma de indivíduos homens de 15 a 29 anos.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Número de Homicídios Homens Jovens, por UF {min(year)}–{max(year)}") ) |>
  
  #Exportando tabela.
  rio::export(x= _ ,"base/homic/base/n_homicidio_homem_jovem_uf_br.xlsx")

###Taxa de homicídio homem jovem ###


#Tabela formato wide do número de homicídios de jovens.
base |> select(ano,def_uf_resd, tx_homic) |>
  pivot_wider(names_from = ano, values_from =  tx_homic) %>%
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
  #Necessário para colocar o título
  #Nota de rodapé
  add_row(
    def_uf_resd = "Fonte: IBGE - Pesquisa Nacional por Amostra de Domicílios Contínua (PNADc) e MS/SVS/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de homicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X85-Y09 e Y35 - Y36, ou seja, óbitos causados por agressão, intervenção legal e operações de guerra. O número de óbitos e da população foi obtido pela soma de indivíduos homens de 15 e 29 anos de idade.") |>
  #Título da Tabela
  adorn_title(placement = "top",
              col_name = glue::glue("Taxa de Homicídios de Homens Jovens, por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x= _ ,"base/homic/base/tx_homicidio_homem_jovem_uf_br.xlsx")
rm(base)



#Homicídios de crianças de 0 a 4 anos por UF -----------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Tabelas Padrão - Atlas 2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)



#Carregando base populacional. Microdado RIPSA.
load( paste0(dirname(getwd()),"/bases/populacao/ripsa/pop_ripsa.Rdata") ) 
pop <- pop |> 
  #Código do município com seis dígitos
  mutate(cod_mun = substr(cod_mun, 1, 2),
         idade = idade |> as.character() |> as.integer(),
         def_uf_resd = recode_values(as.character(cod_mun),
                                     "11" ~ "Rondônia",
                                     "12" ~ "Acre",
                                     "13" ~ "Amazonas",
                                     "14" ~ "Roraima",
                                     "15" ~ "Pará",
                                     "16" ~ "Amapá",
                                     "17" ~ "Tocantins",
                                     "21" ~ "Maranhão",
                                     "22" ~ "Piauí",
                                     "23" ~ "Ceará",
                                     "24" ~ "Rio Grande do Norte",
                                     "25" ~ "Paraíba",
                                     "26" ~ "Pernambuco",
                                     "27" ~ "Alagoas",
                                     "28" ~ "Sergipe",
                                     "29" ~ "Bahia",
                                     "31" ~ "Minas Gerais",
                                     "32" ~ "Espírito Santo",
                                     "33" ~ "Rio de Janeiro",
                                     "35" ~ "São Paulo",
                                     "41" ~ "Paraná",
                                     "42" ~ "Santa Catarina",
                                     "43" ~ "Rio Grande do Sul",
                                     "50" ~ "Mato Grosso do Sul",
                                     "51" ~ "Mato Grosso",
                                     "52" ~ "Goiás",
                                     "53" ~ "Distrito Federal",
                                     default = NA_character_) ) |>
  #Nome padrão.
  rename(cod_uf_resd = cod_mun) |>
  #Matém idade e anos de interesse
  filter(between(idade,0,4) & ano %in% year) |>
  
  #Variáveis não utilizadas
  select(!c(sexo,idade) ) |>
  #Somatório das idades para encontra a faixa etária desejada.
  summarise(pop_inf04 = sum(pop), .by = c(cod_uf_resd,def_uf_resd,ano) )


#Tabela com homicídios infatil 0 a 4. 
sim_doext |> filter(intencao_homic == "Homicídio" & idade %in% c(0:4)) |>
  #Contagem pela UF DE RESIDÊNCIA
  count(def_uf_resd, cod_uf_resd, ano, .drop = FALSE, name = "homic") -> homic_inf04


#Join entre população infatil e homicídio infantil
left_join(pop,homic_inf04, by = join_by("cod_uf_resd","def_uf_resd","ano") ) -> base
rm(homic_inf04, pop)  

#Acrescentando total Brasil e criando taxa
base |>
  #Adiciona zero, quando não ocorre homicídio no ano, uf e idade de interesse
  mutate(homic = replace_na(homic,0) ) %>%
  bind_rows(. |>
              summarise(def_uf_resd="Brasil" ,
                        pop_inf04 = sum(pop_inf04),
                        homic = sum(homic, na.rm = TRUE), .by=ano) ) |> 
  #Taxa de homicídio. Padrão Atlas. A taxa somente com uma casa decimal.
  mutate(tx_homic = format(round((homic/pop_inf04)*100000,digits = 1) ) |> as.double() ) -> base


#Tabela formato wide do número de homicídios de infantes 0 a 4 anos.
base |> select(ano,def_uf_resd, homic) |>
  pivot_wider(names_from = ano, values_from =  homic) %>%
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
    def_uf_resd = "Fonte: MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de homicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X85-Y09 e Y35 - Y36, ou seja, óbitos causados por agressão, intervenção legal e operações de guerra. O número de óbitos foi obtido pela soma de indivíduos de 0 a 4 anos de idade.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Número de homicídios registrados de infantes (0 a 4 anos), por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x= _ ,"base/homic/base/n_homicidio_infatil04_uf_br.xlsx")


#Tabela formato wide da taxa de homicídios de infantes 0 a 4 anos.
base |> select(ano,def_uf_resd, tx_homic) |>
  pivot_wider(names_from = ano, values_from =  tx_homic) %>%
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
                "Sergipe","Tocantins"), def_uf_resd) ) |>
  # Converte as colunas numéricas para caracteres e substitui pontos por vírgulas.
  #Assim fica mais fácil converter para numérico no excel.
  mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ","))) %>%
  #Nota de rodapé
  add_row(
    def_uf_resd = "Fonte: IBGE - Projeções da População do Brasil e Unidades da Federação por sexo e idade: 2000-2070 e MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de homicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X85-Y09 e Y35 - Y36, ou seja, óbitos causados por agressão, intervenção legal e operações de guerra. O número de óbitos e da população foi obtido pela soma de indivíduos de 0 a 4 anos de idade.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Taxa de homicídios registrados de infantes (0 a 4 anos), por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x = _ ,"base/homic/base/tx_homicidio_infantil04_uf_br.xlsx")




# Homicídio de criança 5 a 14 por ano e UF ---------------------------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Tabelas Padrão - Atlas 2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)
fxet <- c(5:14)

#Carregando base populacional. Microdado RIPSA.
load( paste0(dirname(getwd()),"/bases/populacao/ripsa/pop_ripsa.Rdata") ) 
pop <- pop |> 
  #Código do município com seis dígitos
  mutate(cod_mun = substr(cod_mun, 1, 2),
         idade = idade |> as.character() |> as.integer(),
         def_uf_resd = recode_values(as.character(cod_mun),
                                     "11" ~ "Rondônia",
                                     "12" ~ "Acre",
                                     "13" ~ "Amazonas",
                                     "14" ~ "Roraima",
                                     "15" ~ "Pará",
                                     "16" ~ "Amapá",
                                     "17" ~ "Tocantins",
                                     "21" ~ "Maranhão",
                                     "22" ~ "Piauí",
                                     "23" ~ "Ceará",
                                     "24" ~ "Rio Grande do Norte",
                                     "25" ~ "Paraíba",
                                     "26" ~ "Pernambuco",
                                     "27" ~ "Alagoas",
                                     "28" ~ "Sergipe",
                                     "29" ~ "Bahia",
                                     "31" ~ "Minas Gerais",
                                     "32" ~ "Espírito Santo",
                                     "33" ~ "Rio de Janeiro",
                                     "35" ~ "São Paulo",
                                     "41" ~ "Paraná",
                                     "42" ~ "Santa Catarina",
                                     "43" ~ "Rio Grande do Sul",
                                     "50" ~ "Mato Grosso do Sul",
                                     "51" ~ "Mato Grosso",
                                     "52" ~ "Goiás",
                                     "53" ~ "Distrito Federal",
                                     default = NA_character_) ) |>
  #Nome padrão.
  rename(cod_uf_resd = cod_mun) |>
  #Matém idade e anos de interesse
  filter(idade %in% fxet & ano %in% year) |>
  
  #Variáveis não utilizadas
  select(!c(sexo,idade) ) |>
  #Somatório das idades para encontra a faixa etária desejada.
  summarise(pop_inf5_14 = sum(pop), .by = c(cod_uf_resd,def_uf_resd,ano) )


#Tabela com homicídios infatil 0 a 4. 
sim_doext |> filter(intencao_homic == "Homicídio" & idade %in% fxet) |>
  #Contagem pela UF DE RESIDÊNCIA
  count(def_uf_resd, cod_uf_resd, ano, .drop = FALSE, name = "homic") -> homic_inf5_14


#Join entre população infatil e homicídio infantil
left_join(pop,homic_inf5_14, by = join_by("cod_uf_resd","def_uf_resd","ano") ) -> base
rm(homic_inf5_14, pop)  

#Acrescentando total Brasil e criando taxa
base |>
  #Adiciona zero, quando não ocorre homicídio no ano, uf e idade de interesse
  mutate(homic = replace_na(homic,0) ) %>%
  bind_rows(. |>
              summarise(def_uf_resd="Brasil" ,
                        pop_inf5_14 = sum(pop_inf5_14),
                        homic = sum(homic, na.rm = TRUE), .by=ano) ) |> 
  #Taxa de homicídio. Padrão Atlas. A taxa somente com uma casa decimal.
  mutate(tx_homic = format(round((homic/pop_inf5_14)*100000,digits = 1) ) |> as.double() ) -> base


#Tabela formato wide do número de homicídios de infantes 0 a 4 anos.
base |> select(ano,def_uf_resd, homic) |>
  pivot_wider(names_from = ano, values_from =  homic) %>%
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
    def_uf_resd = "Fonte: MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de homicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X85-Y09 e Y35 - Y36, ou seja, óbitos causados por agressão, intervenção legal e operações de guerra. O número de óbitos foi obtido pela soma de indivíduos de 5 a 14 anos de idade.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Número de homicídios registrados de infantes (5 a 14 anos), por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x= _ ,"base/homic/base/n_homicidio_infatil5_14_uf_br.xlsx")


#Tabela formato wide da taxa de homicídios de infantes 0 a 4 anos.
base |> select(ano,def_uf_resd, tx_homic) |>
  pivot_wider(names_from = ano, values_from =  tx_homic) %>%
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
                "Sergipe","Tocantins"), def_uf_resd) ) |>
  # Converte as colunas numéricas para caracteres e substitui pontos por vírgulas.
  #Assim fica mais fácil converter para numérico no excel.
  mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ","))) %>%
  #Nota de rodapé
  add_row(
    def_uf_resd = "Fonte: IBGE - Projeções da População do Brasil e Unidades da Federação por sexo e idade: 2000-2070 e MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de homicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X85-Y09 e Y35 - Y36, ou seja, óbitos causados por agressão, intervenção legal e operações de guerra. O número de óbitos e da população foi obtido pela soma de indivíduos de 5 a 14 anos de idade.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Taxa de homicídios registrados de infantes (5 a 14 anos), por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x = _ ,"base/homic/base/tx_homicidio_infantil5_14_uf_br.xlsx")


rm(list = base); gc()


# Homicídio adolescente 15 a 19 -------------------------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Tabelas Padrão - Atlas 2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)
fxet <- c(15:19)

#Carregando base populacional. Microdado RIPSA.
load( paste0(dirname(getwd()),"/bases/populacao/ripsa/pop_ripsa.Rdata") ) 
pop <- pop |> 
  #Código do município com seis dígitos
  mutate(cod_mun = substr(cod_mun, 1, 2),
         idade = idade |> as.character() |> as.integer(),
         def_uf_resd = recode_values(as.character(cod_mun),
                                     "11" ~ "Rondônia",
                                     "12" ~ "Acre",
                                     "13" ~ "Amazonas",
                                     "14" ~ "Roraima",
                                     "15" ~ "Pará",
                                     "16" ~ "Amapá",
                                     "17" ~ "Tocantins",
                                     "21" ~ "Maranhão",
                                     "22" ~ "Piauí",
                                     "23" ~ "Ceará",
                                     "24" ~ "Rio Grande do Norte",
                                     "25" ~ "Paraíba",
                                     "26" ~ "Pernambuco",
                                     "27" ~ "Alagoas",
                                     "28" ~ "Sergipe",
                                     "29" ~ "Bahia",
                                     "31" ~ "Minas Gerais",
                                     "32" ~ "Espírito Santo",
                                     "33" ~ "Rio de Janeiro",
                                     "35" ~ "São Paulo",
                                     "41" ~ "Paraná",
                                     "42" ~ "Santa Catarina",
                                     "43" ~ "Rio Grande do Sul",
                                     "50" ~ "Mato Grosso do Sul",
                                     "51" ~ "Mato Grosso",
                                     "52" ~ "Goiás",
                                     "53" ~ "Distrito Federal",
                                     default = NA_character_) ) |>
  #Nome padrão.
  rename(cod_uf_resd = cod_mun) |>
  #Matém idade e anos de interesse
  filter(idade %in% fxet & ano %in% year) |>
  
  #Variáveis não utilizadas
  select(!c(sexo,idade) ) |>
  #Somatório das idades para encontra a faixa etária desejada.
  summarise(pop_inf15_19 = sum(pop), .by = c(cod_uf_resd,def_uf_resd,ano) )


#Tabela com homicídios infatil 0 a 4. 
sim_doext |> filter(intencao_homic == "Homicídio" & idade %in% fxet) |>
  #Contagem pela UF DE RESIDÊNCIA
  count(def_uf_resd, cod_uf_resd, ano, .drop = FALSE, name = "homic") -> homic_inf15_19


#Join entre população infatil e homicídio infantil
left_join(pop,homic_inf15_19, by = join_by("cod_uf_resd","def_uf_resd","ano") ) -> base
rm(homic_inf15_19, pop)  

#Acrescentando total Brasil e criando taxa
base |>
  #Adiciona zero, quando não ocorre homicídio no ano, uf e idade de interesse
  mutate(homic = replace_na(homic,0) ) %>%
  bind_rows(. |>
              summarise(def_uf_resd="Brasil" ,
                        pop_inf15_19 = sum(pop_inf15_19),
                        homic = sum(homic, na.rm = TRUE), .by=ano) ) |> 
  #Taxa de homicídio. Padrão Atlas. A taxa somente com uma casa decimal.
  mutate(tx_homic = format(round((homic/pop_inf15_19)*100000,digits = 1) ) |> as.double() ) -> base


#Tabela formato wide do número de homicídios de infantes 0 a 4 anos.
base |> select(ano,def_uf_resd, homic) |>
  pivot_wider(names_from = ano, values_from =  homic) %>%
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
    def_uf_resd = "Fonte: MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de homicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X85-Y09 e Y35 - Y36, ou seja, óbitos causados por agressão, intervenção legal e operações de guerra. O número de óbitos foi obtido pela soma de indivíduos de 15 a 19 anos de idade.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Número de homicídios registrados de infantes (15 a 19 anos), por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x= _ ,"base/homic/base/n_homicidio_infatil15_19_uf_br.xlsx")


#Tabela formato wide da taxa de homicídios de infantes 0 a 4 anos.
base |> select(ano,def_uf_resd, tx_homic) |>
  pivot_wider(names_from = ano, values_from =  tx_homic) %>%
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
                "Sergipe","Tocantins"), def_uf_resd) ) |>
  # Converte as colunas numéricas para caracteres e substitui pontos por vírgulas.
  #Assim fica mais fácil converter para numérico no excel.
  mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ","))) %>%
  #Nota de rodapé
  add_row(
    def_uf_resd = "Fonte: IBGE - Projeções da População do Brasil e Unidades da Federação por sexo e idade: 2000-2070 e MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de homicídios na UF de residência foi obtido pela soma das seguintes CIDs 10: X85-Y09 e Y35 - Y36, ou seja, óbitos causados por agressão, intervenção legal e operações de guerra. O número de óbitos e da população foi obtido pela soma de indivíduos de 15 a 19 anos de idade.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Taxa de homicídios registrados de infantes (15 a 19 anos), por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x = _ ,"base/homic/base/tx_homicidio_infantil15_19_uf_br.xlsx")

rm(list = ls()); gc()



# Instrumento de óbito de infantes, crianças e adolescentes ---------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Tabelas Padrão - Atlas 2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)

#Tabela
sim_doext |> 
  
  filter(ano %in% year) |>
  
  #Base sim extraida do duckdb
  mutate(idade = idade |> as.integer() ) |>
  
  
  #Adiciona faixa etária de interesse
  mutate(fxet = case_when(
    between(idade, 0, 4) ~ "Infantes (0 a 4 anos)", 
    between(idade, 5, 14) ~ "Crianças (5 a 14 anos)",
    between(idade, 15, 19) ~ "Adolescentes (15 a 19 anos)", .default = "Restante") |> as_factor() |>
      
      #Ordem dos Levels da faixa etária
      fct_relevel("Infantes (0 a 4 anos)", 
                  "Crianças (5 a 14 anos)",
                  "Adolescentes (15 a 19 anos)") ) |> 
  #Ordem dos levels de instrumento
  mutate(instrumento = instrumento |> 
           fct_relevel("PAF", "Perfurante", "Desconhecido", "Contundente", "Enforcamento",
                       "Fogo", "Afogamento", "Veículo", "Envenenamento", "Impacto" ) ) |>
  #Mantém somente homicídios e exclui faixa etária sem interesse.
  filter(fxet != "Restante" & intencao_homic == "Homicídio") |> droplevels() |>
  
  tabyl(instrumento,fxet) %>% adorn_totals(where = c("row","col")) |>
  #Substituir valores absolutos no excel
  rio::export(x = _, "base/eca/base/n_homic_instrumento_eca.xlsx")

# adorn_percentages(denominator  = "col") %>% adorn_pct_formatting(digits = 1) %>%
# adorn_ns(position = "front",  format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") } ) 
