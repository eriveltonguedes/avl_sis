# Anos Potenciais de vida Perdidos - Intencionalidades --------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/eca/APVP_atlas_2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)


#Importa tabela de mortalidade
tab <- readxl::read_excel( paste0(dirname(getwd()),"/bases/Bases Gerais/tabua_mortalidade.xlsx") ) |>
  #Rename para facilitar
  rename(exp_life = expectativa_vida,
         idade = idade_exata) |>
  #Mantém período de interesse
  filter(ano %in% year)

#Anos potenciais de vida perdidos - Intencionalidades no mesmo gráfico
sim_doext |> 
  
  filter(ano %in% year & !intencao %in% c("Indeterminado") ) |>
  
  mutate(
    
  intencao = intencao |> fct_drop(),
  
  ano = ano  |> as.integer(),
  
  idade = idade |> as.integer(),
  #Necessário para join com tábula de mortalidade.
  #Até 2021 a tábua de mortalidade informa exp_life até 80 anos. 
  #A partir de 2022 a tábua de mortalidade informa exp_life até 90 anos.       
  idade = case_when(ano <= 2021 & idade > 80 ~ 80,
                    ano >= 2022 & idade > 90 ~ 90,
                    .default = idade) ) |>
  #Quero o número de óbitos, por idade e ano
   count(ano, idade, intencao, name = "n_obito_idade") -> base


#Join entre a base de óbitos e a tábua de mortalidade
tab |>
  #Todos os sexos
  filter(sexo == "ambos") |> select(!c(sexo) ) |>
  
  left_join(x = _, 
            y = base, by = join_by("ano", "idade") ) |> 
  
  #Anos Potenciais de Vida Perdidos (APVP)
  mutate(
      #Quantidade de anos peridos * a quantidade de óbitos
       apvp = exp_life * n_obito_idade) |> 
  
  filter(idade < 80) |>
  
  #Gráfico em barras apresentando o APVP
  ggplot() +
  geom_col(aes(x=idade,y=apvp, fill = intencao),alpha=0.5, position="identity") +
  scale_x_continuous(breaks = seq(1,90,2) ) + 
  scale_y_continuous(breaks = seq(0,150000,25000),
  labels = scales::label_number(scale_cut = scales::cut_short_scale()) ) +
  guides(fill = guide_legend(position = "inside") ) +
  theme(axis.title.y = element_text(size = 14, face = "bold"),
        axis.text.x = element_text(size=10, face = "bold"),
        legend.position.inside = c(0.7, 0.85),legend.direction = "horizontal",
        legend.text = element_text(size = 17, face="bold"),
        legend.background = element_rect(fill = "transparent", colour = NA)) + 
  labs(fill = "", x = "", y = "APVP (Mil anos)")
ggsave(filename = "base/eca/figura/APVP_intencionalidades.bmp", width = 13,height = 8,dpi=200)
  
rm(list = ls())
 

# Anos potenciais de vida perdido - Polígonos vazados nas outras idades e instrumento do homicídio --------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/eca/APVP_atlas_2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)

#Importa tabela de mortalidade
tab <- readxl::read_excel( paste0(dirname(getwd()),"/bases/Bases Gerais/tabua_mortalidade.xlsx") ) |>
  #Rename para facilitar
  rename(exp_life = expectativa_vida,
         idade = idade_exata) |>
  #Mantém período de interesse
  filter(ano %in% year)

#Anos potenciais de vida perdidos - Instrumento do homicídio
sim_doext |> 
  
  filter(ano %in% year & intencao_homic == "Homicídio") |>
  
  mutate(
    
    intencao_homic = intencao_homic |> fct_drop(),
    
    ano = ano  |> as.integer(),
    
    idade = idade |> as.integer(),
    #Necessário para join com tábula de mortalidade.
    #Até 2021 a tábua de mortalidade informa exp_life até 80 anos. 
    #A partir de 2022 a tábua de mortalidade informa exp_life até 90 anos.       
    idade = case_when(ano <= 2021 & idade > 80 ~ 80,
                      ano >= 2022 & idade > 90 ~ 90,
                      .default = idade) ) |>
  #Quero o número de óbitos, por idade e ano
  count(ano, idade, instrumento, name = "n_obito_idade") -> base

#Join entre a base de homicídios e a tábua de mortalidade
tab |>
  #Todos os sexos
  filter(sexo == "ambos") |> select(!c(sexo) ) |>
  
  left_join(x = _, 
            y = base, by = join_by("ano", "idade") ) |> 
  
  #Anos Potenciais de Vida Perdidos (APVP)
  mutate(
    #Quantidade de anos peridos * a quantidade de óbitos
    apvp = exp_life * n_obito_idade)  -> base

base |>
  
  filter(idade < 80) |>

  ggplot() +
  geom_col(aes(x=idade,y=apvp, fill = instrumento),position="stack") +
  annotate('rect', xmin=30, xmax=80, ymin=0, ymax=Inf, alpha=.7, fill='white') +
  annotate('rect', xmin=-1, xmax=14, ymin=0, ymax=Inf, alpha=.7, fill='white') +
  scale_x_continuous(breaks = seq(0,80,2) ) + 
  scale_y_continuous(breaks = seq(0,1500000,250000),
                     labels = scales::label_number(scale_cut = scales::cut_short_scale() ) ) +
  guides(fill = guide_legend(position = "inside", nrow = 4,title.position = "top") ) +
  theme(legend.title = element_text(size = 13, face = "bold"),
        axis.title.y = element_text(size = 12, face = "bold"),
        axis.text.x = element_text(size=9, face = "bold"),
        legend.position.inside = c(0.7, 0.85),legend.direction = "horizontal",
        legend.text = element_text(size = 11.5, face="bold"),
        legend.background = element_rect(fill = "transparent", colour = NA)) + 
  labs(fill = "Instrumento da causa básica do óbito", x = "", y = "APVP")
ggsave(filename = "base/eca/figura/APVP.bmp", width = 13,height = 10,dpi=250)
ggsave(filename ="base/eca/figura/APVP.eps",width = 15,height = 10,device=cairo_ps, dpi=350)   




#Tabelas - APVP por idade
base


#Tabelas - APVP por idade
sim_doext |> 
  filter(ano %in% year & idade %in% c(15:29) & intencao_homic == "Homicídio") |> droplevels() |>
  #Quero o número de homicídios por idade
  count(idade, name = "n") |> 
  #Anos Potenciais de Vida Perdidos (APVP) - Por idade
  mutate(anos_restantes = 70 - (idade + 0.5),
         apvp = anos_restantes * n) |> view()
summarise(apvp = sum(apvp) )



#Tabelas - APVP intencao
sim_doext |> 
  mutate(intencao = recode(intencao,"h_legal" = "Homicídio")) |>
  filter(ano %in% year & idade %in% c(0:69)) |> droplevels() |>
  #Quero o número de homicídios por idade
  group_by(intencao) |>
  count(idade, name = "n") |> 
  #Anos Potenciais de Vida Perdidos (APVP) - Por idade
  mutate(anos_restantes = 70 - (idade + 0.5),
         apvp = anos_restantes * n) |> 
  #Valor total de APVP de jovens
  filter(idade %in% c(15:29) ) |> summarise(apvp = sum(apvp) )

#Tabelas - APVP instrumento
sim_doext |> 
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
         prop = (apvp/total)*100)


