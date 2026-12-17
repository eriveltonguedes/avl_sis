

# Tabelas quedas idoso ----------------------------------------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Idoso/quedas.R")
#Importação base cid10
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_96_24.Rdata"))
#Últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)

#Base contagem de quedas
sim_doext |>
          
  filter(  #Últimos dez anos
           ano %in% year &
           #Mantém somente idosos
           idade >= 60 &
           #Mantém base de quedas
           str_detect(
             str_to_upper(causabas),
             paste(
               "^W00", #Queda no mesmo nível envolvendo gelo e neve
               "^W01", #Queda no mesmo nível por escorregão, tropeção ou passos em falsos [traspés]
               "^W02", #Queda envolvendo patins de rodas ou para gelo, esqui ou pranchas de rodas
               "^W03", #Outras quedas no mesmo nível por colisão com ou empurrão por outra pessoa
               "^W04", #Queda, enquanto estava sendo carregado ou apoiado por outra(s) pessoa(s)
               "^W05", #Queda envolvendo uma cadeira de rodas
               "^W06", #Queda de um leito
               "^W07", #Queda de uma cadeira
               "^W08", #Queda de outro tipo de mobília
               "^W09", #Queda envolvendo equipamento de “playground”
               "^W10", #Queda em ou de escadas ou degraus
               "^W11", #Queda em ou de escadas de mão
               "^W12", #Queda em ou de um andaime
               "^W13", #Queda de ou para fora de edifícios ou outras estruturas
               "^W14", #Queda de árvore,
               "^W15", #Queda de penhasco
               "^W16", #Mergulho ou pulo na água causando outro traumatismo que não afogamento ou submersão
               "^W17", #Outras quedas de um nível a outro
               "^W18", #Outras quedas no mesmo nível
               "^W19", #Queda sem especificação
               sep = "|")  ) ) |>
  #Contagem de quedas, por UF resd e ano
  summarise(n_queda = n(),
            .by = c(def_uf_resd,ano) ) %>%
  
  bind_rows(. |>
              summarise(def_uf_resd = "Brasil" |> as.factor(),
                        n_queda = sum(n_queda), .by = ano) ) -> queda

#Importando população 60+
#Caminho do excel com pnadc
excel_pnadc <- paste0(dirname(getwd()),"/bases/populacao/PNADc/Pop-PNADc-60+.xlsx") 
#Importação e empilhando os últimos dez anos da PNADc
pop_pnadc_idoso <- map_dfr(
  #Tail informa que desejamos os últimos dez anos da pnadc
  .x = tail(readxl::excel_sheets(excel_pnadc), 11),
  
  ~ readxl::read_excel(path = excel_pnadc, sheet = .x) ) |>
  #Selecionando população geral de idosos
  select(uf=UF,ano,pop=Pop)


#Tratando População PNADc
pop_pnadc_idoso |> 
  mutate(uf = uf |> as_factor() ) |> 
  #Excluindo as regiões.
  filter(!(uf %in% c("Norte","Centro Oeste","Nordeste","Sudeste","Sul"))) -> pop_pnadc_idoso

#Acrescentado população Brasil
pop_pnadc_idoso |> 
  summarise(pop = sum(pop), .by = ano) |>
  mutate(uf = "Brasil" |> as_factor()) |>
  bind_rows(pop_pnadc_idoso) -> pop_pnadc_idoso

#Removendo pnadcs, exceto pop_pnadc_idoso
rm(list = setdiff(ls(), c("queda", "pop_pnadc_idoso","year") ) )


#Join pop idoso e base quedas
left_join(x = pop_pnadc_idoso,
          y = queda, 
          by = c("ano","uf"= "def_uf_resd") ) |>
  mutate(tx_qd = format(round((n_queda/pop)*100000,digits = 1) ) |> as.numeric() ) -> base


#Tabela formato wide do de óbitos de idosos por queda
base |> select(ano,uf,n_queda) |>
  
  pivot_wider(names_from = ano, values_from = n_queda, values_fill = 0) %>%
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
    uf = "Fonte: MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de óbitos por queda UF de residência foi obtido pela soma das seguintes CIDs 10: W00-W19.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Óbitos de idoso por queda, por UF {min(year)}–{max(year)}") )  |>
  #Exportando tabela.
  rio::export(x = _ ,"base/idoso/base/n_queda_idoso_uf_br.xlsx")


#Tabela formato wide da taxa de óbitos por queda em idosos
base |> select(ano, uf, tx_qd) |>
  
  pivot_wider(names_from = ano, values_from = tx_qd, values_fill = 0) %>%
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
    uf = "Fonte: IBGE - Pesquisa Nacional por Amostra de Domicílios Contínua (PNADc) e MS/SVSA/CGIAE - Sistema de Informações sobre Mortalidade - SIM. Elaboração: Diest/Ipea e FBSP. Nota: O número de óbitos por queda UF de residência foi obtido pela soma das seguintes CIDs 10: W00-W19.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Taxa de óbitos por queda em idosos, por UF {min(year)}–{max(year)}") ) |> 
  #Exportando tabela.
  rio::export(x = _ ,"base/idoso/base/tx_queda_idoso_uf_br.xlsx")


# Pirâmide homic x queda --------------------------------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Idoso/quedas.R")
#Importação base cid10
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_96_24.Rdata"))
#Importação base cid9
load(paste0(dirname(getwd()),"/bases/sim/RData/simcid9.RData"))

### Bind cid10 quedas com cid9 quedas
#Base cid10 com óbitos externos e quedas
sim_doext |>
  #Exclusão de sexo desconhecido
  filter(!is.na(idade) & !def_sexo %in% c("Ignorado","Missing") &
           #C  
           #Mantém base de quedas
           str_detect(
             str_to_upper(causabas),
             paste(
               "^W00", #Queda no mesmo nível envolvendo gelo e neve
               "^W01", #Queda no mesmo nível por escorregão, tropeção ou passos em falsos [traspés]
               "^W02", #Queda envolvendo patins de rodas ou para gelo, esqui ou pranchas de rodas
               "^W03", #Outras quedas no mesmo nível por colisão com ou empurrão por outra pessoa
               "^W04", #Queda, enquanto estava sendo carregado ou apoiado por outra(s) pessoa(s)
               "^W05", #Queda envolvendo uma cadeira de rodas
               "^W06", #Queda de um leito
               "^W07", #Queda de uma cadeira
               "^W08", #Queda de outro tipo de mobília
               "^W09", #Queda envolvendo equipamento de “playground”
               "^W10", #Queda em ou de escadas ou degraus
               "^W11", #Queda em ou de escadas de mão
               "^W12", #Queda em ou de um andaime
               "^W13", #Queda de ou para fora de edifícios ou outras estruturas
               "^W14", #Queda de árvore,
               "^W15", #Queda de penhasco
               "^W16", #Mergulho ou pulo na água causando outro traumatismo que não afogamento ou submersão
               "^W17", #Outras quedas de um nível a outro
               "^W18", #Outras quedas no mesmo nível
               "^W19", #Queda sem especificação
               sep = "|")  ) ) |>
  #Variáveis de interesse
  select(ano,idade,def_sexo) -> cid10

#Base cid9
cid9 |> 
  mutate(
    #idade. 1º Transformar em numérica
    idade = idade |> as.character() |> as.integer(),
    #Reduzir 400 da idade
    idade = case_when(
      #Existe idade registrada como 000. São idades missing
      idade == 000 ~ NA_integer_,
      idade <= 400 ~ 0,
      idade > 400 ~ idade - 400,
      .default = NA),
    #Sexo    
    def_sexo = case_when(
      sexo == "1" ~ "Homem",
      sexo == "2" ~ "Mulher",
      .default = "Missing") |> as_factor() ) |>
  
  #Mantém somente óbito por quedas
  filter(
    
    !is.na(idade) & !def_sexo %in% c("Ignorado","Missing") &
    
    str_detect(causabas,
               #CID9 de quedas
               paste("^880", #Queda em ou de escada ou degraus
                     "^881", #Queda em ou de escada de mão e andaim
                     "^882", #Queda de ou fora de edifíc ou out cons
                     "^883", #Queda em buraco ou out abertur em sup
                     "^884", #Outras quedas de um nível a outro
                     "^885", #Qued mesm nív escorreg tropeç ou trasp
                     "^886", #Queda mesmo nível p colisão ou empurr
                     "^887", #Fratura de causa não especificada
                     "^888", #Outras quedas ou não especificadas
                     sep = "|") ) ) |>  
  
  select(ano, def_sexo, idade) |>
  
  bind_rows(cid10) -> base

base |>
  
  filter(ano %in% c(1980, 1990, 2000, 2010, 2022) ) |>  # anos de interesse
  
  count(ano, def_sexo, idade) |>
  
  mutate(n = ifelse(def_sexo == "Homem", -n, n) ) |>
  
  ggplot(aes(x = idade, y = n, fill = def_sexo)) +
  
  geom_col() + coord_flip() +
  
  scale_y_continuous(labels = abs) +
  
  scale_x_continuous(breaks = seq(0,120,10) ) +
  
  facet_wrap(~ ano, nrow = 1) +
  
  labs(
    fill = "",
    x     = "Idade",
    y     = "Óbitos por queda") +
  
  theme_minimal() +
  theme( 
    strip.text = element_text(face = "bold"), 
    
    axis.title = element_text(size = 8, face = "bold"),
    
    legend.position = c(0.1,0.95),
    legend.text = element_text(size = 10, face = "bold"),
    legend.key.size = unit(0.2, "cm"),
    
    legend.margin = margin(t = -10),
    legend.box.margin = margin(t = -10),
    
    plot.margin = margin(5, 5, 0, 5),
    panel.spacing = unit(0.5, "lines"),
    panel.grid.minor = element_blank() ) -> qd
rm(base,cid10)




#Gráfico Homicídio
sim_doext |>
  filter(intencao_homic == "Homicídio" & !def_sexo %in% c("Ignorado","Missing") & !is.na(idade) ) |>
  select(ano,idade,def_sexo) -> cid10

#Base cid9. Óbitos por homicídio
cid9 |> 
  mutate(
    #idade. 1º Transformar em numérica
    idade = idade |> as.character() |> as.integer(),
    #Reduzir 400 da idade
    idade = case_when(
      #Existe idade registrada como 000. São idades missing
      idade == 000 ~ NA_integer_,
      idade <= 400 ~ 0,
      idade > 400 ~ idade - 400,
      .default = NA),
    #Sexo    
    def_sexo = case_when(
      sexo == "1" ~ "Homem",
      sexo == "2" ~ "Mulher",
      .default = "Missing") |> as_factor() ) |>
  
  #Mantém somente óbito por homicídio
  filter(
    str_detect(causabas,
               #CID9 de homicídio
               paste("^960", #Luta briga e violação
                     "^961", #Ataque subst corrosiv ou cáust exc env
                     "^962", #Envenenamento intencion prov out pess
                     "^963", #Homicídio estrangulamento e enforcam
                     "^964", #Homicídio por submersão (afogamento)
                     "^965", #Ataque com armas de fogo ou explosivo
                     "^966", #Ataque com instrumen cortante penetr
                     "^967", #Síndr crian espan e out form maus trat
                     "^968", #Ataque out proced especific e ñ espec
                     "^969", #Efeitos tard les infl intenc out pess
                     "^970", #Lesão p intervenção legal armas de fog
                     "^971", #Lesão p intervenção legal com explosiv
                     "^972", #Lesão por intervenção legal com gás
                     "^973", #Les p interv legal com obj contundente
                     "^974", #Les interv leg instr cortan e penetr
                     "^975", #Les intervenção legal c out meios esp
                     "^976", #Lesão intervenção legal meios ñ espec
                     "^977", #Efeitos tardios les inflig interv leg
                     "^978", #Execução legal
                       sep = "|") ) ) |>  
  
  filter(!is.na(idade) & !def_sexo %in% c("Ignorado","Missing") ) |>
  
  select(ano, def_sexo, idade)  |>
  
  bind_rows(cid10) -> base


base |>
  
  filter(ano %in% c(1980, 1990, 2000, 2010, 2022) ) |>  # anos de interesse
  
  count(ano, def_sexo, idade) |>
  
  mutate(n = ifelse(def_sexo == "Homem", -n, n) ) |>
  
  ggplot(aes(x = idade, y = n, fill = def_sexo)) +
  
  geom_col() + coord_flip() +
  
  scale_y_continuous(labels = abs) +
  
  #scale_x_continuous(breaks = seq(0,120,10) ) +
  
  facet_wrap(~ ano, nrow = 1) +
  
  labs(
    fill = "",
    x     = "Idade",
    y     = "Óbitos por homicídio") +
  
  theme_minimal() +
  theme( 
    strip.text = element_text(face = "bold"), 
    
    axis.title = element_text(size = 8, face = "bold"),
    
    legend.position = c(0.1,0.95),
    legend.text = element_text(size = 10, face = "bold"),
    legend.key.size = unit(0.2, "cm"),
    
    legend.margin = margin(t = -10),
    legend.box.margin = margin(t = -10),
    
    plot.margin = margin(5, 5, 0, 5),
    panel.spacing = unit(0.5, "lines"),
    panel.grid.minor = element_blank() ) -> homic



library(patchwork)


qd / homic
ggsave(filename = "base/idoso/figuras/quedaxhomic_hist.bmp", width = 9, height = 6.5, dpi=250)



# Pirâmidade etária proporcional homic x queda   --------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Idoso/quedas.R")
#Importação base cid10
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_96_24.Rdata"))
#Importação base cid9
load(paste0(dirname(getwd()),"/bases/sim/RData/simcid9.RData"))

### Bind cid10 quedas com cid9 quedas
#Base cid10 com óbitos externos e quedas
sim_doext |>
  #Exclusão de sexo desconhecido e idade missing
  filter(!is.na(idade) & !def_sexo %in% c("Ignorado","Missing") ) |>
  #Variável indicando intenção queda, homicídio e outras
  mutate(
    
    idade = replace_when(idade,
                         idade >= 100 ~ 100),
    
    intencionalidade = 
      case_when(
        #Homicídio
        intencao_homic == "Homicídio" ~ "Homicídio",
        str_detect(
          str_to_upper(causabas),
          paste(
            "^W00", #Queda no mesmo nível envolvendo gelo e neve
            "^W01", #Queda no mesmo nível por escorregão, tropeção ou passos em falsos [traspés]
            "^W02", #Queda envolvendo patins de rodas ou para gelo, esqui ou pranchas de rodas
            "^W03", #Outras quedas no mesmo nível por colisão com ou empurrão por outra pessoa
            "^W04", #Queda, enquanto estava sendo carregado ou apoiado por outra(s) pessoa(s)
            "^W05", #Queda envolvendo uma cadeira de rodas
            "^W06", #Queda de um leito
            "^W07", #Queda de uma cadeira
            "^W08", #Queda de outro tipo de mobília
            "^W09", #Queda envolvendo equipamento de “playground”
            "^W10", #Queda em ou de escadas ou degraus
            "^W11", #Queda em ou de escadas de mão
            "^W12", #Queda em ou de um andaime
            "^W13", #Queda de ou para fora de edifícios ou outras estruturas
            "^W14", #Queda de árvore,
            "^W15", #Queda de penhasco
            "^W16", #Mergulho ou pulo na água causando outro traumatismo que não afogamento ou submersão
            "^W17", #Outras quedas de um nível a outro
            "^W18", #Outras quedas no mesmo nível
            "^W19", #Queda sem especificação
            sep = "|") ) ~ "Quedas", 
        .default = "Outros" ) ) |>
  
  #Variáveis de interesse
  select(ano,idade, def_sexo, intencionalidade) -> base_cid10  

#Base cid9
cid9 |> 
  mutate(
    #idade. 1º Transformar em numérica
    idade = idade |> as.character() |> as.integer(),
    #Reduzir 400 da idade
    idade = case_when(
      #Existe idade registrada como 000. São idades missing
      idade == 000 ~ NA_integer_,
      idade <= 400 ~ 0,
      idade > 400 ~ idade - 400,
      .default = NA),
    #Idade superior a 100, igual a 100
    idade = replace_when(idade,
                         idade >= 100 ~ 100),
    #Sexo    
    def_sexo = case_when(
      sexo == "1" ~ "Homem",
      sexo == "2" ~ "Mulher",
      .default = "Missing") |> as_factor(),
    #Variável intencionalidade
    
    intencionalidade = case_when(
      
      str_detect(causabas,
                 #CID9 de homicídio
                 paste("^960", #Luta briga e violação
                       "^961", #Ataque subst corrosiv ou cáust exc env
                       "^962", #Envenenamento intencion prov out pess
                       "^963", #Homicídio estrangulamento e enforcam
                       "^964", #Homicídio por submersão (afogamento)
                       "^965", #Ataque com armas de fogo ou explosivo
                       "^966", #Ataque com instrumen cortante penetr
                       "^967", #Síndr crian espan e out form maus trat
                       "^968", #Ataque out proced especific e ñ espec
                       "^969", #Efeitos tard les infl intenc out pess
                       "^970", #Lesão p intervenção legal armas de fog
                       "^971", #Lesão p intervenção legal com explosiv
                       "^972", #Lesão por intervenção legal com gás
                       "^973", #Les p interv legal com obj contundente
                       "^974", #Les interv leg instr cortan e penetr
                       "^975", #Les intervenção legal c out meios esp
                       "^976", #Lesão intervenção legal meios ñ espec
                       "^977", #Efeitos tardios les inflig interv leg
                       "^978", #Execução legal
                       sep = "|") ) ~ "Homicídio",
      #Quedas
      str_detect(causabas,
                 #CID9 de quedas
                 paste("^880", #Queda em ou de escada ou degraus
                       "^881", #Queda em ou de escada de mão e andaim
                       "^882", #Queda de ou fora de edifíc ou out cons
                       "^883", #Queda em buraco ou out abertur em sup
                       "^884", #Outras quedas de um nível a outro
                       "^885", #Qued mesm nív escorreg tropeç ou trasp
                       "^886", #Queda mesmo nível p colisão ou empurr
                       "^887", #Fratura de causa não especificada
                       "^888", #Outras quedas ou não especificadas
                       sep = "|") ) ~ "Quedas",
      .default = "Outros") ) |>
  #Mantém somente óbito por quedas
  filter(
    
    !is.na(idade) & !def_sexo %in% c("Ignorado","Missing") ) |>
  
  #Variáveis de interesse
  select(ano,idade, def_sexo, intencionalidade)  |> 
  
  bind_rows(base_cid10) -> base
rm(base_cid10)



df_prop <- base |>
  filter(ano %in% c(1980, 1990, 2000, 2010, 2022)) |>
  count(ano, def_sexo, idade, intencionalidade) |>
  group_by(ano, def_sexo, idade) |>
  mutate(prop = n / sum(n) * 100) |>
  ungroup() |>
  mutate(prop = if_else(def_sexo == "Homem", -prop, prop))

df_prop |>
  ggplot(aes(x = idade, y = prop, fill = intencionalidade)) +
  
  geom_col() + coord_flip() +
  
  scale_x_continuous(breaks = seq(0,100,5) ) +
  
  scale_y_continuous(
    labels = ~ paste0(abs(.x), "%"),
    expand = expansion(mult = 0.05) ) +
  
  geom_hline(yintercept = 0, color = "black", linewidth = 0.8) +
  
  facet_wrap(~ ano, nrow = 1) +
  
  guides(fill = guide_legend(position = "inside", title = NULL, nrow = 1,byrow = TRUE) ) +
  
  labs(
    #title = "Proporção de Intencionalidade por Idade e Sexo",
    x     = "Idade",
    y     = "◄ Homem (%)                    Mulher (%) ►") +
  
  theme_minimal() +
  
  theme(
    axis.text = element_text(size = 6),
    axis.title = element_text(size = 8),
    
    strip.text       = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    
    # Posiciona a legenda no canto inferior direito
    legend.position.inside  = c(0.99, 0.00001),   # x = direita, y = baixo
    legend.justification    = c("right", "bottom"),
    
    legend.background = element_blank(),
    
    legend.text = element_text(size = 10, face = "bold"),
    legend.key.size = unit(0.2, "cm"),
  
    legend.margin = margin(t = -10),
    legend.box.margin = margin(t = -10),
    
    plot.margin = margin(5, 5, 0, 5),
    panel.spacing = unit(0.5, "lines") )

ggsave(filename = "base/idoso/figuras/quedaxhomic_piramidade_prop.bmp", width = 9, height = 6.5, dpi=250)
ggsave(filename = "base/idoso/figuras/quedaxhomic_piramidade_prop.eps", width = 9,height = 6.5,dpi=250)







# Série temporal homicídio x quedas ---------------------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Idoso/quedas.R")
#Importação base cid10
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_96_24.Rdata"))
#Importação base cid9
load(paste0(dirname(getwd()),"/bases/sim/RData/simcid9.RData"))

### Bind cid10 quedas com cid9 quedas
#Base cid10 com óbitos externos e quedas
sim_doext |>
  #Exclusão de sexo desconhecido
  filter(!def_sexo %in% c("Ignorado","Missing") &
           #C  
           #Mantém base de quedas
           str_detect(
             str_to_upper(causabas),
             paste(
               "^W00", #Queda no mesmo nível envolvendo gelo e neve
               "^W01", #Queda no mesmo nível por escorregão, tropeção ou passos em falsos [traspés]
               "^W02", #Queda envolvendo patins de rodas ou para gelo, esqui ou pranchas de rodas
               "^W03", #Outras quedas no mesmo nível por colisão com ou empurrão por outra pessoa
               "^W04", #Queda, enquanto estava sendo carregado ou apoiado por outra(s) pessoa(s)
               "^W05", #Queda envolvendo uma cadeira de rodas
               "^W06", #Queda de um leito
               "^W07", #Queda de uma cadeira
               "^W08", #Queda de outro tipo de mobília
               "^W09", #Queda envolvendo equipamento de “playground”
               "^W10", #Queda em ou de escadas ou degraus
               "^W11", #Queda em ou de escadas de mão
               "^W12", #Queda em ou de um andaime
               "^W13", #Queda de ou para fora de edifícios ou outras estruturas
               "^W14", #Queda de árvore,
               "^W15", #Queda de penhasco
               "^W16", #Mergulho ou pulo na água causando outro traumatismo que não afogamento ou submersão
               "^W17", #Outras quedas de um nível a outro
               "^W18", #Outras quedas no mesmo nível
               "^W19", #Queda sem especificação
               sep = "|")  ) ) |>
  #Variáveis de interesse
  count(ano, def_sexo, name = "n_queda") -> cid10

#Base cid9
cid9 |> 
  mutate(
    #Sexo    
    def_sexo = case_when(
      sexo == "1" ~ "Homem",
      sexo == "2" ~ "Mulher",
      .default = "Missing") |> as_factor() ) |>
  
  #Mantém somente óbito por quedas
  filter(
    str_detect(causabas,
               #CID9 de quedas
               paste("^880", #Queda em ou de escada ou degraus
                     "^881", #Queda em ou de escada de mão e andaim
                     "^882", #Queda de ou fora de edifíc ou out cons
                     "^883", #Queda em buraco ou out abertur em sup
                     "^884", #Outras quedas de um nível a outro
                     "^885", #Qued mesm nív escorreg tropeç ou trasp
                     "^886", #Queda mesmo nível p colisão ou empurr
                     "^887", #Fratura de causa não especificada
                     "^888", #Outras quedas ou não especificadas
                     sep = "|") ) ) |>  
  
  filter(!def_sexo %in% c("Ignorado","Missing") ) |>
  
  count(ano, def_sexo, name = "n_queda") |>
  
  bind_rows(cid10) -> queda
rm(cid10)

sim_doext |> 
  filter(intencao_homic == "Homicídio" & !def_sexo %in% c("Ignorado","Missing") ) |>
  count(ano, def_sexo, name = "n_homic") -> cid10
  

#Base cid9. Óbitos por homicídio
cid9 |> 
  mutate(
    #Sexo    
    def_sexo = case_when(
      sexo == "1" ~ "Homem",
      sexo == "2" ~ "Mulher",
      .default = "Missing") |> as_factor() ) |>
  
  #Mantém somente óbito por homicídio
  filter(
    str_detect(causabas,
               #CID9 de homicídio
               paste("^960", #Luta briga e violação
                     "^961", #Ataque subst corrosiv ou cáust exc env
                     "^962", #Envenenamento intencion prov out pess
                     "^963", #Homicídio estrangulamento e enforcam
                     "^964", #Homicídio por submersão (afogamento)
                     "^965", #Ataque com armas de fogo ou explosivo
                     "^966", #Ataque com instrumen cortante penetr
                     "^967", #Síndr crian espan e out form maus trat
                     "^968", #Ataque out proced especific e ñ espec
                     "^969", #Efeitos tard les infl intenc out pess
                     "^970", #Lesão p intervenção legal armas de fog
                     "^971", #Lesão p intervenção legal com explosiv
                     "^972", #Lesão por intervenção legal com gás
                     "^973", #Les p interv legal com obj contundente
                     "^974", #Les interv leg instr cortan e penetr
                     "^975", #Les intervenção legal c out meios esp
                     "^976", #Lesão intervenção legal meios ñ espec
                     "^977", #Efeitos tardios les inflig interv leg
                     "^978", #Execução legal
                     sep = "|") ) ) |>  
  
  filter(!def_sexo %in% c("Ignorado","Missing") ) |>
  
  count(ano, def_sexo, name = "n_homic") |>
  
  bind_rows(cid10) -> homic
  
 

left_join(homic, queda,
          by = join_by(ano, def_sexo) ) |> 
  pivot_longer(cols = c(n_homic,n_queda), 
               names_to = "obito") -> base
rm(cid10,homic,queda)  
  

                #Gráfico Quedas x homicídios
#Anos onde o rótulo será exibido
anos_label <- c(1980, 1990, 2000, 2010, 2020, 2024)

#Base auxiliar com apenas os anos selecionados
df_label <- base |>
  filter(ano %in% anos_label) |>
  mutate(ano = make_date(ano, 1),
         obito = recode(obito,
                        n_homic = "Homicídio",
                        n_queda = "Queda"))

 base |>
   
   mutate(ano = make_date(ano,1),
          obito = recode(obito,
                         n_homic = "Homicídio",
                         n_queda = "Queda") ) |> 
  #Gráfico
  ggplot() +
  
  geom_line(aes(x = ano, y = value, color = obito) ) +
   
  geom_point(aes(x = ano, y = value, color = obito) ) +
   
   ggrepel::geom_text_repel(
     data = df_label,                              
     aes(x     = ano,
         y     = value,
         color = obito,
         label = format(value, big.mark = ".", decimal.mark = ",") ),
     nudge_y = 10, size = 3,  force_pull = 0.01, show.legend = FALSE,
     seed = 787) +
  
  facet_wrap(vars(def_sexo), scales = "free", nrow = 2) + 
   
  guides(color = guide_legend(position = "inside", title = NULL, nrow = 1) ) +
   
   
  scale_x_date(
     NULL,
     breaks = scales::breaks_width("2 years"),
     labels = scales::label_date("'%y"), 
     expand = c(0.009,0.009) )  +
   
  labs(y = "Nº de óbitos") +
   
   theme(
     strip.text = element_text(face = "bold"),
     axis.title.y = element_text(face = "bold"),
     legend.text = element_text(face = "bold"),
     legend.position.inside = c(0.15,0.9),
     legend.key = element_blank(),
     legend.background = element_blank(),
     panel.grid.minor = element_blank(),
     
     legend.margin = margin(t = -10),
     legend.box.margin = margin(t = -10),
     
     plot.margin = margin(5, 5, 0, 5),
     panel.spacing = unit(0.5, "lines") )
   
ggsave(filename = "base/idoso/figuras/quedaxhomic_serie.bmp", width = 9, height = 6.5, dpi=250)
ggsave(filename = "base/idoso/figuras/quedaxhomic_serie.eps", width = 9,height = 6.5,dpi=250)



# Série de populações -----------------------------------------------------
library(tidyverse)
library(janitor)


#População geral
#Caminho do excel com pnadc
excel_pnadc <- paste0(dirname(getwd()),"/bases/populacao/PNADc/Pop_Geral_UFs_PNADc.xlsx") 

#Importação e empilhando os últimos dez anos da PNADc
pop_pnadc <- map_dfr(
  #Tail informa que desejamos os últimos dez anos da pnadc
  .x = tail(readxl::excel_sheets(excel_pnadc), 11),
  
  ~ readxl::read_excel(path = excel_pnadc, sheet = .x) ) |>
  
  #Selecionando população geral
  select(UF,ano, pop_geral = Pop)
rm(excel_pnadc)

#Tratamento base com população PNADc
pop_pnadc |> rename(def_reg_resd = UF) |>
  #Excluindo as regiões. Não utilizado
  filter( def_reg_resd %in% c("Norte","Centro Oeste","Nordeste","Sudeste","Sul") ) |>
  
  bind_rows(
    #Importa base do DataSus
    readr::read_delim("C:/Users/gabli/Desktop/pop_geral.csv", 
                      delim = ";", escape_double = FALSE, trim_ws = TRUE) |>
      pivot_longer(cols = !c(def_reg_resd),
                   names_to = "ano",
                   values_to = "pop_geral", 
                   names_transform = list(ano = as.integer) ) )  -> pop_geral
rm(pop_pnadc)

##Importando população de Jovens
#Caminho do excel com pnadc
excel_pnadc <- paste0(dirname(getwd()),"/bases/populacao/PNADc/Pop_Jovens_UFs_PNADc.xlsx") 

#Importação e empilhando os últimos dez anos da PNADc
pop_pnadc <- map_dfr(
  #Tail informa que desejamos os últimos dez anos da pnadc
  .x = tail(readxl::excel_sheets(excel_pnadc), 11),
  
  ~ readxl::read_excel(path = excel_pnadc, sheet = .x) ) |>
  
  #Selecionando população geral
  select(UF,ano, pop_jovem = Pop)
rm(excel_pnadc)

#Tratamento base com população PNADc
pop_pnadc |> rename(def_reg_resd = UF) |>
  #Excluindo as regiões. Não utilizado
  filter( def_reg_resd %in% c("Norte","Centro Oeste","Nordeste","Sudeste","Sul") ) |>
  
  bind_rows(
#Importa base do DataSus
readr::read_delim("C:/Users/gabli/Desktop/ibge_cnv_popuf110527179_218_14_144.csv", 
                      delim = ";", escape_double = FALSE, trim_ws = TRUE) |>
  pivot_longer(cols = !c(def_reg_resd),
               names_to = "ano",
               values_to = "pop_jovem", 
               names_transform = list(ano = as.integer) ) )  -> pop_jovem
rm(pop_pnadc)




##Importando população de Jovens
#Caminho do excel com pnadc
excel_pnadc <- paste0(dirname(getwd()),"/bases/populacao/PNADc/Pop-PNADc-60+.xlsx") 

#Importação e empilhando os últimos dez anos da PNADc
pop_pnadc <- map_dfr(
  #Tail informa que desejamos os últimos dez anos da pnadc
  .x = tail(readxl::excel_sheets(excel_pnadc), 11),
  
  ~ readxl::read_excel(path = excel_pnadc, sheet = .x) ) |>
  
  #Selecionando população geral
  select(UF,ano, pop_idoso = Pop)
rm(excel_pnadc)

#Tratamento base com população PNADc
pop_pnadc |> rename(def_reg_resd = UF) |>
  #Excluindo as regiões. Não utilizado
  filter( def_reg_resd %in% c("Norte","Centro Oeste","Nordeste","Sudeste","Sul") )  |>
  
   bind_rows(

     readr::read_delim("C:/Users/gabli/Desktop/pop_idoso.csv",
delim = ";", escape_double = FALSE, trim_ws = TRUE) |>
       pivot_longer(cols = !c(def_reg_resd),
                    names_to = "ano",
                    values_to = "pop_idoso",
                    names_transform = list(ano = as.integer) ) ) -> pop_idoso
 rm(pop_pnadc)



left_join(pop_geral,pop_jovem) |>
  left_join(pop_idoso) |>
  # pivot_wider(id_cols = def_reg_resd,
  #             names_from = ano,
  #             values_from = c(pop_jove))
  arrange(def_reg_resd,ano) |> rio::export(x = _, "pop_jovem_idoso_regs.xlsx")

















