library(tidyverse)
library(janitor)

#Declarando pasta raiz
here::i_am("Rotinas/Mulher/sinan_base_antiga_mulher_atlas_2026.R")
#Importando base
load(paste0(dirname(getwd()),"/bases/sinan_violencia/sinan_14_24_transtorno.RData") )
#Ano de interesse. Último ano
year <- as.integer(format(Sys.Date(), "%Y")) - 2


# Todos os grupos de violência - Exceto autoprovocada ---------------------

### Notificações de mulheres vítimas de violência

sinan |> filter(grupo_viol != "Autoprovocada" & cs_sexo == "F") |>
  
  summarise(Notificações = n(),
           .by = ano_not) |> 
  
  mutate(across(.cols = everything(), .fns = as.character ) ) |>
  #Adiciona nota de rodapé.
  add_row(
  ano_not = glue::glue("Fonte: Sinan/MS. Elaboração: Diest/Ipea e FBSP. Nota: Microdados do Sinan referentes a {year} são preliminares e foram coletados em março de {year+2}. Não foram incluídos os casos de violência em que o único autor é a própria vítima.") ) |>
  #Título da tabela
  adorn_title(col_name = glue::glue("Total de Notificações de Violência Não letal contra mulher ({year-10} - {year})"),
  #Nome da variável            
  row_name = "Ano", placement = "top") |> 
  #Exportando
  rio::export(x = _, "base/mulheres/base/sinan/geral/sinan_notificacoes_viol_mulher.xlsx")
  

### Notificações de mulheres vítimas de violência, por raça/cor
sinan |> filter(grupo_viol != "Autoprovocada" & cs_sexo == "F") |> 
  #Replace do label Ignorado por Missing
  mutate(cs_raca = cs_raca |> replace_values("Ignorado" ~ "Missing") |> fct_drop() ) |>  
  
  tabyl(ano_not,cs_raca) %>% adorn_totals(where=c("col","row")) %>% 
  
  adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1, affix_sign = TRUE,) |> 
  
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") } ) |>
  
  mutate(across(.cols = everything(), .fns = as.character ) ) |>
  #Adiciona nota de rodapé.
  add_row(
  ano_not = glue::glue("Fonte: Sinan/MS. Elaboração: Diest/Ipea e FBSP.
                       Nota: A categoria missing contém valores faltantes e a categoria Ignorado. Microdados do Sinan referentes a {year} são preliminares e foram coletados em março de {year+2}.
                       Não foram incluídos os casos de violência em que o único autor é a própria vítima.") )  |> as_tibble() |>
  #Título da tabela
  adorn_title(col_name = glue::glue("Total de Notificações de Violência Não letal contra mulher, por raça\\cor ({year-10} - {year})"),
              row_name = "Ano de Notificação" ) |>
  #Exportando
  rio::export(x = _, "base/mulheres/base/sinan/geral/sinan_notificacoes_viol_mulher_racacor.xlsx") 


### Notificações de mulheres vítimas de violência, por tipo de violência 
sinan |> filter(grupo_viol != "Autoprovocada" & cs_sexo == "F") |>
  #Label de missing nos NAs
  mutate(t_viol = fct_na_value_to_level(t_viol, level = "Missing") |> fct_drop() ) |>  
  
  tabyl(ano_not,t_viol) %>% adorn_totals(where=c("col","row")) |>
  
  adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1, affix_sign = TRUE,) |> 
  
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") } ) |>
  
  mutate(across(.cols = everything(), .fns = as.character ) ) |>
  #Adiciona nota de rodapé.
  add_row(
  ano_not = glue::glue("Fonte: Sinan/MS. Elaboração: Diest/Ipea e FBSP.
                       Nota: Microdados do Sinan referentes a {year} são preliminares e foram coletados em março de {year+2}.
                       Não foram incluídos os casos de violência em que o único autor é a própria vítima.") )  |> as_tibble() |>
  #Título da tabela
  adorn_title(col_name = glue::glue("Total de Notificações de Violência Não letal contra mulher, por tipo de violência ({year-10} - {year})"),
              row_name = "Ano de Notificação") |>
  
  #Exportando
  rio::export(x = _, "base/mulheres/base/sinan/geral/sinan_notificacoes_viol_mulher_t_viol.xlsx") 
   

### Notificações de mulheres vítimas de violência, por local da ocorrência 
sinan |> filter(grupo_viol != "Autoprovocada" & cs_sexo == "F") |> 
  #Label de missing nos NAs
  mutate(local_ocor = fct_na_value_to_level(local_ocor, level = "Missing") |>
           #Ignorado como missing
           replace_values("Ignorado" ~ "Missing") |> fct_drop()  ) |>  
  
  tabyl(ano_not,local_ocor) %>% adorn_totals(where=c("col","row"))  |>
  
  adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1, affix_sign = TRUE,) |> 
  
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") } ) |>
  
  mutate(across(.cols = everything(), .fns = as.character ) ) |>
  #Adiciona nota de rodapé.
  add_row(
    ano_not = glue::glue("Fonte: Sinan/MS. Elaboração: Diest/Ipea e FBSP.
                       Nota: A categoria missing contém valores faltantes e a categoria Ignorado. Microdados do Sinan referentes a {year} são preliminares e foram coletados em março de {year+2}.
                       Não foram incluídos os casos de violência em que o único autor é a própria vítima.") )  |> as_tibble() |>
  #Título da tabela
  adorn_title(col_name = glue::glue("Total de Notificações de Violência Não letal contra mulher, por local de ocorrência ({year-10} - {year})"),
              row_name = "Ano de Notificação") |>
  #Exportando
  rio::export(x = _, "base/mulheres/base/sinan/geral/sinan_notificacoes_viol_mulher_local_ocor.xlsx") 


### Notificações de mulheres vítimas de violência, por situação conjugal 
sinan |> filter(grupo_viol != "Autoprovocada" & cs_sexo == "F") |>
  
  mutate(sit_conjug = fct_na_value_to_level(sit_conjug, level = "Missing") |>
           #Ignorado como missing
           replace_values("Ignorado" ~ "Missing") |> fct_drop() ) |> 
  
  tabyl(ano_not,sit_conjug) %>% adorn_totals(where=c("col","row"))  |>
  
  adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1, affix_sign = TRUE,) |> 
  
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") } ) |>
  
  mutate(across(.cols = everything(), .fns = as.character ) ) |>
  #Adiciona nota de rodapé.
  add_row(
    ano_not = glue::glue("Fonte: Sinan/MS. Elaboração: Diest/Ipea e FBSP.
                       Nota:A categoria missing contém valores faltantes e a categoria Ignorado. Microdados do Sinan referentes a {year} são preliminares e foram coletados em março de {year+2}.
                       Não foram incluídos os casos de violência em que o único autor é a própria vítima.") )  |> as_tibble() |>
  #Título da tabela
  adorn_title(col_name = glue::glue("Total de Notificações de Violência Não letal contra mulher, por situação conjugal ({year-10} - {year})"),
              row_name = "Ano de Notificação") |>
  #Exportando
  rio::export(x = _, "base/mulheres/base/sinan/geral/sinan_notificacoes_viol_mulher_sit_conj.xlsx") 


### Notificações de mulheres vítimas de violência, por reincidência
sinan |> filter(grupo_viol != "Autoprovocada" & cs_sexo == "F") |>
  
  mutate(out_vezes = fct_na_value_to_level(out_vezes, level = "Missing") |>
           #Ignorado como missing
           replace_values("Ignorado" ~ "Missing") |> fct_drop() ) |> 
  
  tabyl(ano_not,out_vezes) %>% adorn_totals(where=c("col","row"))  |>
  
  adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1, affix_sign = TRUE,) |> 
  
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") } ) |>
  
  mutate(across(.cols = everything(), .fns = as.character ) ) |>
  #Adiciona nota de rodapé.
  add_row(
    ano_not = glue::glue("Fonte: Sinan/MS. Elaboração: Diest/Ipea e FBSP.
                       Nota:A categoria missing contém valores faltantes e a categoria Ignorado. Microdados do Sinan referentes a {year} são preliminares e foram coletados em março de {year+2}.
                       Não foram incluídos os casos de violência em que o único autor é a própria vítima.") )  |> as_tibble() |>
  #Título da tabela
  adorn_title(col_name = glue::glue("Total de Notificações de Violência Não letal contra mulher, por reincidência ({year-10} - {year})"),
              row_name = "Ano de Notificação") |>
  #Exportando
  rio::export(x = _, "base/mulheres/base/sinan/geral/sinan_notificacoes_viol_mulher_out_vezes.xlsx") 


### Notificações de mulheres vítimas de violência, por faixa etária
#Criando faixa etária Mulher+
sinan %>% mutate(fxet = as.factor( 
  case_when(nu_idade_n<=4009 ~ "0 a 9",
            nu_idade_n>=4010  & nu_idade_n<=4014 ~ "10 a 14",
            nu_idade_n>=4015  & nu_idade_n<=4019 ~ "15 a 19",
            nu_idade_n>=4020  & nu_idade_n<=4024 ~ "20 a 24",
            nu_idade_n>=4025  & nu_idade_n<=4029 ~ "25 a 29",
            nu_idade_n>=4030  & nu_idade_n<=4034 ~ "30 a 34",
            nu_idade_n>=4035  & nu_idade_n<=4039 ~ "35 a 39",
            nu_idade_n>=4040  & nu_idade_n<=4044 ~ "40 a 44",
            nu_idade_n>=4045  & nu_idade_n<=4049 ~ "45 a 49",
            nu_idade_n>=4050  & nu_idade_n<=4054 ~ "50 a 54",
            nu_idade_n>=4055  & nu_idade_n<=4059 ~ "55 a 59",
            nu_idade_n>=4060  & nu_idade_n<=4064 ~ "60 a 64",
            nu_idade_n>=4065  & nu_idade_n<=4069 ~ "65 a 69",
            nu_idade_n>=4070  & nu_idade_n<=4074 ~ "70 a 74",
            nu_idade_n>=4075  & nu_idade_n<=4079 ~ "75 a 79",
            nu_idade_n>=4080  & !is.na(nu_idade_n) ~ "80 ou mais",
            is.na(nu_idade_n) ~ "Missing"))) -> sinan

#Tabela notificação por faixa etária.
sinan |> 
  
  filter(grupo_viol != "Autoprovocada" & cs_sexo == "F") |>
  
  tabyl(fxet,ano_not) %>% adorn_totals(where=c("col","row"))  |>
  
  adorn_percentages(denominator = "col") %>%  adorn_pct_formatting(digits = 1, affix_sign = TRUE,) |> 
  
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") } ) |>
  
  mutate(across(.cols = everything(), .fns = as.character ) ) |>
  #Adiciona nota de rodapé.
  add_row(
    fxet = glue::glue("Fonte: Sinan/MS. Elaboração: Diest/Ipea e FBSP.
                       Nota: Microdados do Sinan referentes a {year} são preliminares e foram coletados em março de {year+2}.
                       Não foram incluídos os casos de violência em que o único autor é a própria vítima.") )  |> as_tibble() |>
  #Título da tabela
  adorn_title(col_name = glue::glue("Total de Notificações de Violência Não letal contra mulher, por faixa etária ({year-10} - {year})"),
              row_name = "Ano de Notificação")  |>
  #Exportando
  rio::export(x = _, "base/mulheres/base/sinan/geral/sinan_notificacoes_viol_mulher_fxet.xlsx") 

#Grupo\Autoria da Violência
sinan |> filter(grupo_viol != "Autoprovocada" & cs_sexo == "F"  & ano_not %in% year) |>
  tabyl(grupo_viol, show_missing_levels = FALSE, show_na = FALSE) |> arrange(desc(n)) |> adorn_totals(where = "row")  |>
  adorn_pct_formatting(digits = 1) |> 
  rio::export(x = _, "base/mulheres/base/sinan_mulher_grupo_viol.xlsx")

#Proporção dos prováveis autores\grupo de violência

#Tipo de violência, nos grupos\autorias da violência
sinan |> filter(grupo_viol != "Autoprovocada"  & cs_sexo == "F"  & ano_not %in% year) |>
  tabyl(t_viol,grupo_viol,#cs_raca,
        show_missing_levels = FALSE, show_na = FALSE) %>% adorn_totals(where=c("col","row")) %>%
  adorn_percentages(denominator = "col") %>%  adorn_pct_formatting(digits = 1, affix_sign = TRUE,) |> 
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") } ) |>
  adorn_title(row_name = "Tipo de Violência", col_name = "Grupo agressor", placement = "combined") |>
  rio::export(x=_,"base/mulheres/base/sinan_t_violência_por_grupo_autoria.xlsx")
#Das violências domésticas, x% são violência física.  


#Local de Ocorrência da violência 
sinan |> filter(grupo_viol != "Autoprovocada" & cs_sexo == "F" & ano_not %in% year) |>
  #Ordem de apresentação de local de ocorrência
  mutate(local_ocor = local_ocor |> fct_relevel("Residência","Via pública",
                                                "Ignorado","Outro","Bar ou similar",
                                                "Comércio/Serviços","Escola",
                                                "Habitação coletiva","Local de prática esportiva",
                                                "Indústrias/Construção") ) |> 
  tabyl(local_ocor,grupo_viol,#cs_raca,
        show_missing_levels = FALSE, show_na = FALSE) %>% adorn_totals(where=c("col","row")) %>%
  adorn_percentages(denominator = "col") %>%  adorn_pct_formatting(digits = 1,affix_sign = TRUE) |> 
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") }) |>
  adorn_title(row_name = "Local da ocorrência", col_name = "Grupo agressor", placement = "combined")  |>
  rio::export(x=_,"base/mulheres/base/sinan_local_ocor_por_grupo_autoria.xlsx")
#Das violências domésticas, x% ocorrem na residência. 


#Situação conjugal
sinan |> filter(grupo_viol != "Autoprovocada" &  cs_sexo == "F" & ano_not %in% year) |>
  tabyl(sit_conjug,grupo_viol,#cs_raca,
        show_missing_levels = FALSE, show_na = FALSE) %>% adorn_totals(where=c("col","row")) %>%
  adorn_percentages(denominator = "col") %>% adorn_pct_formatting(digits = 1,affix_sign = TRUE) |> 
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") }) |> 
  adorn_title(row_name = "Situação Conjugal", col_name = "Grupo agressor", placement = "combined") |>
  rio::export(x=_,"base/mulheres/base/sinan_situacao_conjugal_por_grupo_autoria.xlsx")
#Das violências domésticas, x% são Solteiras. 

#Ocorreu outraz vezes?
sinan |> filter(grupo_viol != "Autoprovocada" & cs_sexo == "F" & ano_not %in% year) |> droplevels() |>
  tabyl(out_vezes,grupo_viol,#fxet,
        show_missing_levels = FALSE, show_na = FALSE) %>% 
  adorn_totals(where=c("col","row")) %>%
  adorn_percentages(denominator = "col") %>% adorn_pct_formatting(digits = 1,affix_sign = TRUE) |> 
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") }) |> 
  adorn_title(row_name = "Reincidência", col_name = "Grupo agressor", placement = "combined") |>
  rio::export(x=_,"base/mulheres/base/sinan_ocorreu_outra_vez_por_grupo_autoria.xlsx")
#Das violências domésticas, x% a violência é repetição. 

#Instrumento da ocorrência
# sinan |> filter(grupo_viol != "Autoprovocada" &  cs_sexo == "F" & ano_not %in% year) |>
#   tabyl(ag_corte,grupo_viol,#cs_raca,
#         show_missing_levels = FALSE, show_na = FALSE) %>% adorn_totals(where=c("col","row")) %>%
#   adorn_percentages(denominator = "col") %>%  adorn_pct_formatting(digits = 1,affix_sign = TRUE) |> 
#   adorn_ns(position = "front")
#Das violências domésticas, x% utilizam arma de fogo


# ##Horário da agressão por dia da semana
# sinan |> filter(grupo_viol != "Autoprovocada" & grupo_viol == "Doméstica" & cs_sexo == "F" & ano_not %in% year) |>
#   #Criando dia da Semana
#   mutate(wday = lubridate::wday(dt_notific, label = TRUE),
#   #Criando faixa de horários
#   # f_hora_ocor = hora_ocor |> as.character() |> as.numeric() ) |>
#   f_hora_ocor = hora_ocor |> as.POSIXct(format = "%H:%M") |> floor_date("1 hour")  ) |> 
#   #count(hora_ocor,f_hora_ocor) |> view()
# 
#   tabyl(f_hora_ocor,wday,
#   show_missing_levels = TRUE, show_na = TRUE) %>% adorn_totals(where=c("col","row")) %>%
#   adorn_percentages(denominator = "col") %>%  adorn_pct_formatting(digits = 1,affix_sign = TRUE) |>
#   adorn_ns(position = "front")

#Criando faixa etária Mulher+
sinan %>% mutate(fxet = as.factor( 
  case_when(nu_idade_n<=4009 ~ "0 a 9",
            nu_idade_n>=4010  & nu_idade_n<=4014 ~ "10 a 14",
            nu_idade_n>=4015  & nu_idade_n<=4019 ~ "15 a 19",
            nu_idade_n>=4020  & nu_idade_n<=4024 ~ "20 a 24",
            nu_idade_n>=4025  & nu_idade_n<=4029 ~ "25 a 29",
            nu_idade_n>=4030  & nu_idade_n<=4034 ~ "30 a 34",
            nu_idade_n>=4035  & nu_idade_n<=4039 ~ "35 a 39",
            nu_idade_n>=4040  & nu_idade_n<=4044 ~ "40 a 44",
            nu_idade_n>=4045  & nu_idade_n<=4049 ~ "45 a 49",
            nu_idade_n>=4050  & nu_idade_n<=4054 ~ "50 a 54",
            nu_idade_n>=4055  & nu_idade_n<=4059 ~ "55 a 59",
            nu_idade_n>=4060  & nu_idade_n<=4064 ~ "60 a 64",
            nu_idade_n>=4065  & nu_idade_n<=4069 ~ "65 a 69",
            nu_idade_n>=4070  & nu_idade_n<=4074 ~ "70 a 74",
            nu_idade_n>=4075  & nu_idade_n<=4079 ~ "75 a 79",
            nu_idade_n>=4080  & !is.na(nu_idade_n) ~ "80 ou mais",
            is.na(nu_idade_n) ~ "Sem informação"))) -> sinan

# #Faixa etária por autoria\grupo de violência
# sinan |> filter(grupo_viol != "Autoprovocada" & cs_sexo == "F" & ano_not %in% year) |> droplevels() |>
#   tabyl(fxet,autor_sexo,
#         show_missing_levels = FALSE, show_na = FALSE) %>%
#   adorn_totals(where=c("col","row") ) %>%
#   adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1,affix_sign = TRUE) |>
#   adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") }) |>
#   adorn_title(row_name = "Faixa Etária", col_name = "sexo do Agressor", placement = "combined") 
# #   rio::export(x=_,"faixa_etaria_sexo_autor_por_grupo_autoria.xlsx")

#Faixa etária por autoria\grupo de violência
sinan |> filter(grupo_viol != "Autoprovocada" & cs_sexo == "F" & ano_not %in% year) |> droplevels() |>
  tabyl(fxet,grupo_viol,#autor_sexo,
        show_missing_levels = FALSE, show_na = FALSE) %>% 
  adorn_totals(where=c("col","row") ) %>%
  adorn_percentages(denominator = "col") %>%  adorn_pct_formatting(digits = 1,affix_sign = TRUE) |> 
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") }) |> 
  adorn_title(row_name = "Faixa Etária", col_name = "Grupo Agressor", placement = "combined") |>
  rio::export(x=_,"base/mulheres/base/sinan_faixa_etaria_por_grupo_autoria.xlsx")
#Das violências domésticas, x% são na faixa 30 a 34. 
#Olhar sexo do provável autor da agressão.


# Violência Doméstica -----------------------------------------------------
library(tidyverse)
library(janitor)

#Declarando pasta raiz
here::i_am("Rotinas/Mulher/sinan_base_antiga_mulher_atlas_2026.R")
#Importando base
load(paste0(dirname(getwd()),"/bases/sinan_violencia/sinan_14_24_transtorno.RData") )
#Ano de interesse. Último ano
year <- as.integer(format(Sys.Date(), "%Y")) - 2


### Notificações de mulheres vítimas de doméstica
sinan |> filter(grupo_viol == "Doméstica" & cs_sexo == "F") |>
  
  summarise(Notificações = n(),
            .by = ano_not) |> 
  
  mutate(across(.cols = everything(), .fns = as.character ) ) |>
  #Adiciona nota de rodapé.
  add_row(
    ano_not = glue::glue("Fonte: Sinan/MS. Elaboração: Diest/Ipea e FBSP. Nota: Microdados do Sinan referentes a {year} são preliminares e foram coletados em março de {year+2}. Não foram incluídos os casos de violência em que o único autor é a própria vítima.") ) |>
  #Título da tabela
  adorn_title(col_name = glue::glue("Total de Notificações de Violência Doméstica contra mulher ({year-10} - {year})"),
              #Nome da variável            
              row_name = "Ano", placement = "top") |>
  #Exportando
  rio::export(x = _, "base/mulheres/base/sinan/domestica/sinan_notificacoes_viol_domest.xlsx")


### Notificações de mulheres vítimas de violência doméstica, por raça/cor
sinan |> filter(grupo_viol == "Doméstica" & cs_sexo == "F") |> 
  #Replace do label Ignorado por Missing
  mutate(cs_raca = cs_raca |> replace_values("Ignorado" ~ "Missing") |> fct_drop() ) |>  
  
  tabyl(ano_not,cs_raca) %>% adorn_totals(where=c("col","row")) %>% 
  
  adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1, affix_sign = TRUE,) |> 
  
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") } ) |>
  
  mutate(across(.cols = everything(), .fns = as.character ) ) |>
  #Adiciona nota de rodapé.
  add_row(
    ano_not = glue::glue("Fonte: Sinan/MS. Elaboração: Diest/Ipea e FBSP.
                       Nota: A categoria missing contém valores faltantes e a categoria Ignorado. Microdados do Sinan referentes a {year} são preliminares e foram coletados em março de {year+2}.
                       Não foram incluídos os casos de violência em que o único autor é a própria vítima.") )  |> as_tibble() |>
  #Título da tabela
  adorn_title(col_name = glue::glue("Total de Notificações de Violência Não letal contra mulher, por raça\\cor ({year-10} - {year})"),
              row_name = "Ano de Notificação" ) |>
  #Exportando
  rio::export(x = _, "base/mulheres/base/sinan/domestica/sinan_notificacoes_viol_domest_racacor.xlsx") 


### Notificações de mulheres vítimas de violência doméstica, por tipo de violência 
sinan |> filter(grupo_viol == "Doméstica" & cs_sexo == "F") |>
  #Label de missing nos NAs
  mutate(t_viol = fct_na_value_to_level(t_viol, level = "Missing") |> fct_drop() ) |>  
  
  tabyl(ano_not,t_viol) %>% adorn_totals(where=c("col","row")) |>
  
  adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1, affix_sign = TRUE,) |> 
  
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") } ) |>
  
  mutate(across(.cols = everything(), .fns = as.character ) ) |>
  #Adiciona nota de rodapé.
  add_row(
    ano_not = glue::glue("Fonte: Sinan/MS. Elaboração: Diest/Ipea e FBSP.
                       Nota: Microdados do Sinan referentes a {year} são preliminares e foram coletados em março de {year+2}.
                       Não foram incluídos os casos de violência em que o único autor é a própria vítima.") )  |> as_tibble() |>
  #Título da tabela
  adorn_title(col_name = glue::glue("Total de Notificações de Violência doméstica contra mulher, por tipo de violência ({year-10} - {year})"),
              row_name = "Ano de Notificação") |>
  
  #Exportando
  rio::export(x = _, "base/mulheres/base/sinan/domestica/sinan_notificacoes_viol_domest_t_viol.xlsx") 


### Notificações de mulheres vítimas de violência doméstica, por local da ocorrência 
sinan |> filter(grupo_viol == "Doméstica" & cs_sexo == "F") |> 
  #Label de missing nos NAs
  mutate(local_ocor = fct_na_value_to_level(local_ocor, level = "Missing") |>
           #Ignorado como missing
           replace_values("Ignorado" ~ "Missing") |> fct_drop()  ) |>  
  
  tabyl(ano_not,local_ocor) %>% adorn_totals(where=c("col","row"))  |>
  
  adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1, affix_sign = TRUE,) |> 
  
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") } ) |>
  
  mutate(across(.cols = everything(), .fns = as.character ) ) |>
  #Adiciona nota de rodapé.
  add_row(
    ano_not = glue::glue("Fonte: Sinan/MS. Elaboração: Diest/Ipea e FBSP.
                       Nota: A categoria missing contém valores faltantes e a categoria Ignorado. Microdados do Sinan referentes a {year} são preliminares e foram coletados em março de {year+2}.
                       Não foram incluídos os casos de violência em que o único autor é a própria vítima.") )  |> as_tibble() |>
  #Título da tabela
  adorn_title(col_name = glue::glue("Total de Notificações de Violência doméstica contra mulher, por local de ocorrência ({year-10} - {year})"),
              row_name = "Ano de Notificação") |>
  #Exportando
  rio::export(x = _, "base/mulheres/base/sinan/domestica/sinan_notificacoes_viol_domest_local_ocor.xlsx") 


### Notificações de mulheres vítimas de violência doméstica, por situação conjugal 
sinan |> filter(grupo_viol == "Doméstica" & cs_sexo == "F") |>
  
  mutate(sit_conjug = fct_na_value_to_level(sit_conjug, level = "Missing") |>
           #Ignorado como missing
           replace_values("Ignorado" ~ "Missing") |> fct_drop() ) |> 
  
  tabyl(ano_not,sit_conjug) %>% adorn_totals(where=c("col","row"))  |>
  
  adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1, affix_sign = TRUE,) |> 
  
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") } ) |>
  
  mutate(across(.cols = everything(), .fns = as.character ) ) |>
  #Adiciona nota de rodapé.
  add_row(
    ano_not = glue::glue("Fonte: Sinan/MS. Elaboração: Diest/Ipea e FBSP.
                       Nota:A categoria missing contém valores faltantes e a categoria Ignorado. Microdados do Sinan referentes a {year} são preliminares e foram coletados em março de {year+2}.
                       Não foram incluídos os casos de violência em que o único autor é a própria vítima.") )  |> as_tibble() |>
  #Título da tabela
  adorn_title(col_name = glue::glue("Total de Notificações de Violência doméstica contra mulher, por situação conjugal ({year-10} - {year})"),
              row_name = "Ano de Notificação") |>
  #Exportando
  rio::export(x = _, "base/mulheres/base/sinan/domestica/sinan_notificacoes_viol_domest_sit_conj.xlsx") 


### Notificações de mulheres vítimas de violência doméstica, por reincidência
sinan |> filter(grupo_viol == "Doméstica" & cs_sexo == "F") |>
  
  mutate(out_vezes = fct_na_value_to_level(out_vezes, level = "Missing") |>
           #Ignorado como missing
           replace_values("Ignorado" ~ "Missing") |> fct_drop() ) |> 
  
  tabyl(ano_not,out_vezes) %>% adorn_totals(where=c("col","row"))  |>
  
  adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1, affix_sign = TRUE,) |> 
  
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") } ) |>
  
  mutate(across(.cols = everything(), .fns = as.character ) ) |>
  #Adiciona nota de rodapé.
  add_row(
    ano_not = glue::glue("Fonte: Sinan/MS. Elaboração: Diest/Ipea e FBSP.
                       Nota:A categoria missing contém valores faltantes e a categoria Ignorado. Microdados do Sinan referentes a {year} são preliminares e foram coletados em março de {year+2}.
                       Não foram incluídos os casos de violência em que o único autor é a própria vítima.") )  |> as_tibble() |>
  #Título da tabela
  adorn_title(col_name = glue::glue("Total de Notificações de Violência doméstica contra mulher, por reincidência ({year-10} - {year})"),
              row_name = "Ano de Notificação") |>
  #Exportando
  rio::export(x = _, "base/mulheres/base/sinan/domestica/sinan_notificacoes_viol_domest_out_vezes.xlsx") 


### Notificações de mulheres vítimas de violência, por faixa etária
#Criando faixa etária Mulher+
sinan %>% mutate(fxet = as.factor( 
  case_when(nu_idade_n<=4009 ~ "0 a 9",
            nu_idade_n>=4010  & nu_idade_n<=4014 ~ "10 a 14",
            nu_idade_n>=4015  & nu_idade_n<=4019 ~ "15 a 19",
            nu_idade_n>=4020  & nu_idade_n<=4024 ~ "20 a 24",
            nu_idade_n>=4025  & nu_idade_n<=4029 ~ "25 a 29",
            nu_idade_n>=4030  & nu_idade_n<=4034 ~ "30 a 34",
            nu_idade_n>=4035  & nu_idade_n<=4039 ~ "35 a 39",
            nu_idade_n>=4040  & nu_idade_n<=4044 ~ "40 a 44",
            nu_idade_n>=4045  & nu_idade_n<=4049 ~ "45 a 49",
            nu_idade_n>=4050  & nu_idade_n<=4054 ~ "50 a 54",
            nu_idade_n>=4055  & nu_idade_n<=4059 ~ "55 a 59",
            nu_idade_n>=4060  & nu_idade_n<=4064 ~ "60 a 64",
            nu_idade_n>=4065  & nu_idade_n<=4069 ~ "65 a 69",
            nu_idade_n>=4070  & nu_idade_n<=4074 ~ "70 a 74",
            nu_idade_n>=4075  & nu_idade_n<=4079 ~ "75 a 79",
            nu_idade_n>=4080  & !is.na(nu_idade_n) ~ "80 ou mais",
            is.na(nu_idade_n) ~ "Missing"))) -> sinan

#Tabela notificação por faixa etária.
sinan |> 
  
  filter(grupo_viol == "Doméstica" & cs_sexo == "F") |>
  
  tabyl(fxet,ano_not) %>% adorn_totals(where=c("col","row"))  |>
  
  adorn_percentages(denominator = "col") %>%  adorn_pct_formatting(digits = 1, affix_sign = TRUE,) |> 
  
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") } ) |>
  
  mutate(across(.cols = everything(), .fns = as.character ) ) |>
  #Adiciona nota de rodapé.
  add_row(
    fxet = glue::glue("Fonte: Sinan/MS. Elaboração: Diest/Ipea e FBSP.
                       Nota: Microdados do Sinan referentes a {year} são preliminares e foram coletados em março de {year+2}.
                       Não foram incluídos os casos de violência em que o único autor é a própria vítima.") )  |> as_tibble() |>
  #Título da tabela
  adorn_title(col_name = glue::glue("Total de Notificações de Violência doméstica contra mulher, por faixa etária ({year-10} - {year})"),
              row_name = "Ano de Notificação")  |>
  #Exportando
  rio::export(x = _, "base/mulheres/base/sinan/domestica/sinan_notificacoes_viol_domest_fxet.xlsx") 




#Faixa etária por tipo de violência
sinan |> filter(grupo_viol != "Autoprovocada" & grupo_viol == "Doméstica" &  cs_sexo == "F" & ano_not %in% year) |>
  tabyl(fxet,t_viol,# autor_sexo,
        show_missing_levels = FALSE, show_na = FALSE
  ) %>% adorn_totals(where=c("col","row")) %>%
  adorn_percentages(denominator = "col") %>%  adorn_pct_formatting(digits = 1,affix_sign = TRUE) |> 
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") }) |>
  adorn_title(row_name = "Faixa Etária", col_name = "Tipo de Violência", placement = "combined") |>
  rio::export(x=_,"base/mulheres/base/sinan_faixa_etaria_por_tipo_violência.xlsx")
#Da viol sexual, 46,8% são na faixa 10 a 14. 


#Situação conjugal, por faixa etária
# sinan |> filter(grupo_viol != "Autoprovocada" & grupo_viol == "Doméstica" & cs_sexo == "Mulher" & ano_not %in% year) |>
#   tabyl(fxet,sit_conjug , show_missing_levels = FALSE, show_na = FALSE
#   ) %>% adorn_totals(where=c("col","row")) %>%
#   adorn_percentages(denominator = "col") %>%  adorn_pct_formatting(digits = 1,affix_sign = TRUE) |> 
#   adorn_ns(position = "front") |> rio::export(x=_,"sit_conju_fext_doméstica.xlsx")
#Das solteiras vítimas de violência doméstica, 18,7 % estão na faixa 10 a 14 anos. 


#Situação conjugal por faixa etária
# sinan |> filter(grupo_viol != "Autoprovocada" & grupo_viol == "Doméstica"  & cs_sexo == "F" & ano_not %in% year) |>
#   tabyl(fxet,sit_conjug , show_missing_levels = FALSE, show_na = FALSE
#   ) %>% adorn_totals(where=c("col","row")) %>%
#   adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1,affix_sign = TRUE) |> 
#   adorn_ns(position = "front")
#Da faixa etária 30 a 34 anos, 44,5% são Casado-União estável.


#Tipo de violência por situação conjugal.
# sinan |> filter(grupo_viol != "Autoprovocada" & grupo_viol == "Doméstica"  & cs_sexo == "F" & ano_not %in% year) |> 
#   tabyl(t_viol,sit_conjug , show_missing_levels = FALSE, show_na = FALSE
#   ) %>% adorn_totals(where=c("col","row")) %>%
#   adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1,affix_sign = TRUE) |> 
#   adorn_ns(position = "front") |> rio::export(x = _, "t_viol_x_sit_conjug_doméstica.xlsx")
#Da violência física, as solteiras são 34,2% das vítimas


#Raça\Cor por tipo de violência
sinan |> filter(grupo_viol != "Autoprovocada" & grupo_viol == "Doméstica"  & cs_sexo == "F" & ano_not %in% year) |> 
  tabyl(cs_raca,t_viol , show_missing_levels = FALSE, show_na = FALSE
  ) %>% adorn_totals(where=c("col","row")) %>%
  adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1,affix_sign = TRUE) |> 
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") }) |>
  adorn_title(row_name = "Raça\\cor", col_name = "Tipo de Violência", placement = "combined") |>
  rio::export(x = _, "base/mulheres/base/sinan_cs_raca_x_t_viol_doméstica.xlsx")

#Raca\cor por escolaridade
sinan |> filter(grupo_viol != "Autoprovocada" & grupo_viol == "Doméstica"  & cs_sexo == "F" & ano_not %in% year) |> 
  #Ordenando escolaridade
  mutate(cs_escol_n = fct_relevel(
    cs_escol_n,"1ª a 4ª série incompleta do EF","4ª série completa do EF (antigo 1° grau)","5ª à 8ª série incompleta do EF (antigo ginásio ou 1° grau)",
    "Ensino fundamental completo (antigo ginásio ou 1° grau)","Ensino médio incompleto (antigo colegial ou 2° grau)","Ensino médio completo (antigo colegial ou 2° grau)",
    "Educação superior incompleta","Educação superior completa","Ignorado","Não se aplica","Missing") ) |>
  tabyl(cs_raca,cs_escol_n , show_missing_levels = FALSE, show_na = FALSE) %>% adorn_totals(where=c("col","row")) %>%
  adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1,affix_sign = TRUE) |> 
  adorn_ns(position = "front") |> rio::export(x = _, "base/mulheres/base/sinan_cs_raca_x_escol_doméstica.xlsx")
#Dos brancos, 5,3% são 1ª a 4ª série incompleta do EF

#Raça\cor por faixa etária
sinan |> filter(grupo_viol != "Autoprovocada" & grupo_viol == "Doméstica"  & cs_sexo == "F" & ano_not %in% year) |> 
  tabyl(fxet,cs_raca , show_missing_levels = FALSE, show_na = FALSE
  ) %>% adorn_totals(where=c("col","row")) %>%
  adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1,affix_sign = TRUE) |> 
  adorn_ns(position = "front") |> rio::export(x = _, "base/mulheres/base/sinan_fxet_x_cs_raca_doméstica.xlsx")
#Na fxet 0 a 9, os brancos são 39,1% 


#Raça\cor por situação conjutal
sinan |> filter(grupo_viol != "Autoprovocada" & grupo_viol == "Doméstica"  & cs_sexo == "F" & ano_not %in% year) |> 
  tabyl(cs_raca,sit_conjug , show_missing_levels = FALSE, show_na = FALSE
  ) %>% adorn_totals(where=c("col","row")) %>%
  adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1,affix_sign = TRUE) |> 
  adorn_ns(position = "front") |> rio::export(x = _, "base/mulheres/base/sinan_cs_raca_x_sit_conj_doméstica.xlsx")
#Dos pardos 32,2% são Casado-União Consensual


#Suspeita de álcool
sinan |> filter(grupo_viol != "Autoprovocada" & grupo_viol == "Doméstica"  & cs_sexo == "F" & ano_not %in% year) |> 
  tabyl(autor_alco) |> rio::export(x=_,"base/mulheres/base/sinan_alco_doméstica.xlsx")
#Em ao menos 33,05% das notificações de violência doméstica contra mulher, o autor estava com suspeita de uso de álcool. 



# Provável autor da agressão, por faixa etária - Violência Domésti --------
library(tidyverse)
library(janitor)
#Declarando pasta raiz
here::i_am("Rotinas/Mulher/sinan_base_antiga_mulher_atlas_2026.R")
#Importando base
load(paste0(dirname(getwd()),"/bases/sinan_violencia/sinan_14_24_transtorno.RData") )
#Ano de interesse. Último ano
year <- as.integer(format(Sys.Date(), "%Y")) - 2

sinan |> 
  #Elaboração faixa etária
  mutate(fxet = as.factor( 
  case_when(nu_idade_n<=4009 ~ "0 a 9",
              nu_idade_n>=4010  & nu_idade_n<=4014 ~ "10 a 14",
              nu_idade_n>=4015  & nu_idade_n<=4019 ~ "15 a 19",
              nu_idade_n>=4020  & nu_idade_n<=4024 ~ "20 a 24",
              nu_idade_n>=4025  & nu_idade_n<=4029 ~ "25 a 29",
              nu_idade_n>=4030  & nu_idade_n<=4034 ~ "30 a 34",
              nu_idade_n>=4035  & nu_idade_n<=4039 ~ "35 a 39",
              nu_idade_n>=4040  & nu_idade_n<=4044 ~ "40 a 44",
              nu_idade_n>=4045  & nu_idade_n<=4049 ~ "45 a 49",
              nu_idade_n>=4050  & nu_idade_n<=4054 ~ "50 a 54",
              nu_idade_n>=4055  & nu_idade_n<=4059 ~ "55 a 59",
              nu_idade_n>=4060  & nu_idade_n<=4064 ~ "60 a 64",
              nu_idade_n>=4065  & nu_idade_n<=4069 ~ "65 a 69",
              nu_idade_n>=4070  & nu_idade_n<=4074 ~ "70 a 74",
              nu_idade_n>=4075  & nu_idade_n<=4079 ~ "75 a 79",
              nu_idade_n>=4080  & !is.na(nu_idade_n) ~ "80 ou mais",
              is.na(nu_idade_n) ~ "Missing") ) ) -> sinan


#Faixa etária por autoria\grupo de violência
sinan |> filter(grupo_viol == "Doméstica"  & cs_sexo == "F" & ano_not %in% last(year) ) |> droplevels() |>
  tabyl(fxet,autor_sexo,
        show_missing_levels = FALSE, show_na = FALSE) %>%
  adorn_totals(where=c("col","row") ) %>%
  adorn_percentages(denominator = "row") %>%  adorn_pct_formatting(digits = 1,affix_sign = TRUE) |>
  adorn_ns(position = "front", format_func = function(x) { format(x, big.mark = ".", decimal.mark = ",") }) |> 
  
  mutate(across(.cols = everything(), .fns = as.character ) ) |>
  
  as_tibble() |>
  
  #adorn_title(row_name = "Faixa Etária", col_name = "sexo do Agressor", placement = "combined")  
  #Adiciona nota de rodapé.
  add_row(
   fxet = glue::glue("Fonte: Sinan/MS. Elaboração: Diest/Ipea e FBSP.
                     Nota: Microdados do Sinan referentes a {year} são preliminares e foram coletados em março de {year+2}.") ) |>
  #Título da tabela
  adorn_title(col_name = glue::glue("Brasil: Percentual de vítimas de violência doméstica e intrafamiliar por sexo do provável autor da agressão. 
                                    Vítimas do sexo feminino ({year})"),
              #Nome da variável            
              row_name = "Ano", placement = "top")  |>
  #Exportando
  rio::export(x=_,"base/mulheres/base/Sinan/domestica/sinan_fxet_provavel_autor_domest.xlsx")


#Gráfico
#Estou elaborando duas bases. 1º Contém a distribuição por faixa etária.
#A 2º contém a distribuição no total da base

bind_rows(

sinan |> filter(grupo_viol == "Doméstica"  & cs_sexo == "F" & ano_not %in% last(year) ) |>
  mutate(
  grupo_viol = grupo_viol |> fct_drop(),   
  autor_sexo = replace_values(autor_sexo, NA ~ "Ignorado") ) |>
  
  count(fxet, autor_sexo) |>
  group_by(fxet) |>
  mutate(prop = n / sum(n) * 100) |>
  ungroup(),

sinan |> filter(grupo_viol == "Doméstica"  & cs_sexo == "F" & ano_not %in% last(year) ) |>
  mutate(
    grupo_viol = grupo_viol |> fct_drop(),   
    autor_sexo = replace_values(autor_sexo, NA ~ "Ignorado") ) |>
  
  count(autor_sexo) |>
  #Adiciona o total na coluna faixa etária
  mutate(fxet = "Total",
         prop = n/sum(n)*100) ) |>
  #Categoria total no final do gráfico 
  mutate(fxet = fct_relevel(fxet, "Total", after = Inf) ) |>

  #Gráfico
  ggplot(aes(x = fxet, y = prop, fill = autor_sexo)) +
  
  geom_col(position = "stack") +
  
  geom_text(aes(label = paste0(round(prop, 1), "%")),
            position = position_stack(vjust = 0.5),
            size = 3, color = "white") +
  
  scale_y_continuous(
    #expand = c(0, 0),
    breaks = seq(0,100,10),  
    labels = scales::percent_format(scale = 1)) +

  labs(
    x  = "",
    y  = "(%) Sexo do provável autor",
    fill = "") +
  theme(
    axis.text.x  = element_text(
                                size = 8, face = "bold"),
    legend.text = element_text(size = 8, face = "bold"),
    legend.position = "bottom",
    legend.key.size = unit(0.3, "cm"),
    legend.margin = margin(t = -10),
    legend.box.margin = margin(t = -10),
    
    plot.margin = margin(5, 5, 0, 5),
    panel.spacing = unit(0.5, "lines") )

ggsave(filename = "base/mulheres/base/Sinan/figuras/autor_sexo_fxet_domest.bmp", width = 15,height = 10,dpi=250)
ggsave(filename = "base/mulheres/base/Sinan/figuras/autor_sexo_fxet_domest.eps", width = 15,height = 10,dpi=350)

  
  
  
  
  
  
  
  
  
  













# Evolução dos tipo de violência contra mulher, violência doméstica  ------------------------------------------
library(tidyverse)
library(janitor)

here::i_am("Rotinas/Mulher/sinan_base_antiga_mulher_atlas_2026.R")
#Carrgando base SINAN Violência
load(paste0(dirname(getwd()),"/bases/sinan_violencia/sinan_14_24_transtorno.Rdata") )
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2);gc()


#Gráfico com quadros das quatro violências
sinan |>
  
  mutate(
  t_viol = fct_recode(t_viol,"V. Psicológica" = "V.Psico") ) |>
  
  filter(
      cs_sexo == "F" &   
      
      t_viol %in% c("Negligência","V.Física","V. Psicológica","V.Sexual") &
      
      grupo_viol == "Doméstica" & ano_not %in% year ) |> droplevels() |>
  
  #contagem de notificações
  count(ano_not, t_viol) |>
  
  ggplot() +
  
  geom_line( aes(x = ano_not, y = n, color = t_viol, group = t_viol) ) + 
  
  geom_point( aes(x = ano_not, y = n, color = t_viol) ) +
  
  ggrepel::geom_text_repel(aes(x= ano_not, y = n, color = t_viol,
                               label = scales::comma(n, big.mark = ".", decimal.mark = ",") ), 
                           size = 6.5, show.legend = FALSE ) +
  
  scale_y_continuous(breaks = seq(0,70000,10000) ) +
  
  guides(color = guide_legend(position = "inside", title.position = "top", nrow = 2) ) +
  
  theme(
    legend.text = element_text(face = "bold",size = 13.5),
    legend.key =  element_rect(fill = "transparent", colour = NA),
    legend.position.inside = c(0.3, 0.9),
    legend.direction = "horizontal",
    legend.background = element_rect(fill = "transparent", colour = NA),
    axis.text.x = element_text(size = 12, face = "bold"), # Tamanho 12 e negrito no X
    axis.text.y = element_text(size = 12),               # Tamanho 12 no Y
    axis.title = element_text(size = 14) ) +
  
  labs(x="Ano de Notificação", y="Número de Notificações", color = "")

ggsave(filename = "base/mulheres/base/Sinan/figuras/V. não letal_eca.bmp", width = 15,height = 10,dpi=250)
ggsave(filename = "base/mulheres/base/Sinan/figuras/V. não letal_eca.eps", width = 15,height = 10,dpi=350)



















# Evolução do tipo de violência contra mulher, violência domética e raça\cor --------
library(tidyverse)
library(janitor)

here::i_am("Rotinas/Mulher/sinan_base_antiga_mulher_atlas_2026.R")
#Carrgando base SINAN Violência
load(paste0(dirname(getwd()),"/bases/sinan_violencia/sinan_14_24_transtorno.Rdata") )
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2);gc()


#Gráfico com quadros das quatro violências
sinan |>
  
  mutate(
    t_viol = fct_recode(t_viol,"V. Psicológica" = "V.Psico"),
    cs_raca = recode_values(x = cs_raca,
                            c("Amarelo", "Branco", "Indígena") ~ "Não Negra",
                            c("Pardo", "Preto") ~ "Negra",
                            default = "Missing") ) |>
  
  filter(
    cs_sexo == "F" &   
      
      t_viol %in% c("Negligência","V.Física","V. Psicológica","V.Sexual") &
      
      grupo_viol == "Doméstica" & ano_not %in% year ) |> droplevels() |>
  
  #contagem de notificações
  count(ano_not,cs_raca, t_viol) |> rio::export(x =_, "base/mulheres/base/Sinan/sinan_evolucao_viol_domes_racacor.xlsx")
  
  mutate(ano_not = ano_not |> as.character() |> make_date(1) ) |>
  
  ggplot() +
  
  geom_line( aes(x = ano_not, y = n, color = cs_raca, group = cs_raca) ) + 
  
  geom_point( aes(x = ano_not, y = n, color = cs_raca) )  +
  
  
  ggrepel::geom_text_repel(aes(x= ano_not, y = n, color = cs_raca,
                               label = scales::comma(n, big.mark = ".", decimal.mark = ",") ),
                           size = 5, show.legend = FALSE ) +
  
  facet_wrap(vars(t_viol), scales = "free") +
  
  scale_x_date(
    NULL,
    breaks = scales::breaks_width("1 years"),
    labels = scales::label_date("'%y") ) + 
  
  guides(color = guide_legend(position = "inside", title.position = "top", nrow = 3) ) +
  
  theme(
    strip.text = element_text(size = 10, face = "bold"),
    legend.text = element_text(face = "bold",size = 11),
    legend.key =  element_rect(fill = "transparent", colour = NA),
    legend.position.inside = c(0.1, 0.9),
    legend.direction = "horizontal",
    legend.background = element_rect(fill = "transparent", colour = NA),
    axis.text.x = element_text(size = 9, face = "bold"), 
    axis.text.y = element_text(size = 9, face = "bold" ),               
    axis.title = element_text(size = 10) ) +
  
  labs(x = "Ano de Notificação", y = "Número de Notificações", color = "")

ggsave(filename = "base/mulheres/base/Sinan/figuras/V. não letal_eca_raca_cor.bmp", width = 15,height = 10,dpi=250)
ggsave(filename = "base/mulheres/base/Sinan/figuras/V. não letal_eca_raca_cor.eps", width = 15,height = 10,dpi=350)





# Evolucao do tipo de violência doméstia contra mulher, por faixa  --------


         Evolução por faixa etária não ficou bom. 
         Olhar gráfico de evolução na seção de eca.


# library(tidyverse)
# library(janitor)
# 
# here::i_am("Rotinas/Mulher/sinan_base_antiga_mulher_atlas_2026.R")
# #Carrgando base SINAN Violência
# load(paste0(dirname(getwd()),"/bases/sinan_violencia/sinan_14_24_transtorno.Rdata") )
# #últimos dez anos
# year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2);gc()
# 
# #Gráfico com quadros das quatro violências
# sinan |>
#   
#   filter(
#     
#       cs_sexo == "F" &   !is.na(idade) &
#       
#       t_viol %in% c("Negligência","V.Física","V.Psico","V.Sexual") &
#       
#       grupo_viol == "Doméstica" & ano_not %in% year ) |> droplevels() |>
#   
#   
#   mutate(
#     # fxet = 
#     #   case_when(idade < 5 ~ "0-4",
#     #             between(idade,5,14) ~ "5-14",
#     #             between(idade,15,24) ~ "15-24",
#     #             between(idade,25,34) ~ "25-34",
#     #             between(idade,35,44) ~ "35-44",
#     #             between(idade,45,54) ~ "45-54",
#     #             between(idade,55,64) ~ "55-64",
#     #             idade >= 65 ~ "65+") |> as_factor(), 
#     
#     t_viol = fct_recode(t_viol,"V. Psicológica" = "V.Psico") ) |> 
#  
#   #contagem de notificações
#   count(ano_not,sit_conjug, t_viol) |> #rio::export(x =_, "base/mulheres/base/Sinan/sinan_evolucao_viol_domes_racacor.xlsx")
# 
#   mutate(ano_not = ano_not |> as.character() |> make_date(1) ) |>
#   
#   ggplot() +
#   
#   geom_line( aes(x = ano_not, y = n, color = sit_conjug, group = sit_conjug) ) + 
#   
#   geom_point( aes(x = ano_not, y = n, color = sit_conjug) )  +
#   
#   
#   ggrepel::geom_text_repel(aes(x= ano_not, y = n, color = sit_conjug,
#                                label = scales::comma(n, big.mark = ".", decimal.mark = ",") ),
#                            size = 5, show.legend = FALSE ) +
#   
#   facet_wrap(vars(t_viol), scales = "free") +
#   
#   scale_x_date(
#     NULL,
#     breaks = scales::breaks_width("1 years"),
#     labels = scales::label_date("'%y") ) + 
#   
#   guides(color = guide_legend(position = "inside", title.position = "top", nrow = 3) ) +
#   
#   theme(
#     strip.text = element_text(size = 10, face = "bold"),
#     legend.text = element_text(face = "bold",size = 11),
#     legend.key =  element_rect(fill = "transparent", colour = NA),
#     legend.position.inside = c(0.1, 0.9),
#     legend.direction = "horizontal",
#     legend.background = element_rect(fill = "transparent", colour = NA),
#     axis.text.x = element_text(size = 9, face = "bold"), 
#     axis.text.y = element_text(size = 9, face = "bold" ),               
#     axis.title = element_text(size = 10) ) +
#   
#   labs(x = "Ano de Notificação", y = "Número de Notificações", color = "")
# 
# # ggsave(filename = "base/mulheres/base/Sinan/figuras/V. não letal_eca_fext.bmp", width = 15,height = 10,dpi=250)
# # ggsave(filename = "base/mulheres/base/Sinan/figuras/V. não letal_eca_fxet.eps", width = 15,height = 10,dpi=350)
# 

