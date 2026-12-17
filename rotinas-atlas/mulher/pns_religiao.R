library(PNSIBGE)
library(tidyverse)
library(srvyr)
library(survey)
#Declaração pasta raíz
here::i_am("Rotinas/Mulher/pns_religiao.R")
 
# Transformação na base ---------------------------------------------------
pns2019_moradorselecionado <- 
   get_pns(year=2019, selected=TRUE)
 
 
load(paste0(dirname(getwd()),"/bases/pns/pns2019moradorselecionado.RData"))
 
 
 pns2019_moradorselecionado <- 
   as_survey(pns2019_moradorselecionado)
 
 pns2019_moradorselecionado %>% 
   mutate(one = 1,
          #Violência psicológica
          viol_psic = case_when(
            V00201=="Sim" | V00202=="Sim" | 
            V00203=="Sim" | V00204=="Sim" | V00205=="Sim" ~ "Sim", 
            .default = "Não"),
          #Violência Física
       viol_fisc = case_when(
           V01401=="Sim" | V01402=="Sim" | V01403=="Sim" | 
           V01404=="Sim" | V01405=="Sim" ~ "Sim", 
           .default = "Não"),
          #Violência Sexual
       viol_sex = case_when(
         V02701=="Sim" | V02702=="Sim" ~ "Sim",
         .default = "Não"),
        fxet = case_when(
          C008 %in% 0:19 ~ "Criança e adolescente",
          C008 %in% 15:29 ~ "Jovens",
          C008 %in% 30:59 ~ "Adultos",
          C008 >= 60 ~ "Idosos")) -> pns2019_moradorselecionado 
 
 
 # Violência Psicológica ---------------------------------------------------

 
 svytotal(~one, 
          design = 
          subset(pns2019_moradorselecionado,
                 viol_psic == "Sim") , na.rm = T)
 
svyby(formula=~one, 
      
       by=~viol_psic,
      
       design=
       subset( 
       pns2019_moradorselecionado, C006 == "Mulher" & c(C008 >= 18 & C008<=130) ),
       
       FUN=svytotal, 
       na.rm=TRUE, 
       vartype=NULL, 
       keep.names = F, 
       row.names=FALSE, 
       keep.var = F)
 

svyby(formula=~one, 
      
      by=~M01901,
      
      design=
        subset( 
          pns2019_moradorselecionado, 
          
          viol_psic == "Sim" &
          
          C006 == "Mulher" & c(C008 >= 18 & C008<=130) ),
      
      FUN=svytotal, 
      na.rm=TRUE, 
      vartype=NULL, 
      keep.names = F, 
      row.names=FALSE, 
      keep.var = F) -> base
 

base |>
  mutate(prop = statistic/sum(statistic)*100 )



pns2019_moradorselecionado |>
  filter(
    C006 == "Mulher",
    viol_psic == "Sim") |>
  group_by(M01901) |>
  summarise(
    n = survey_total(vartype = NULL) ) |>
  mutate(
    prop = n / sum(n) * 100 ) |>
  rename("Distribuição de Religiosidade em vítimas de Violência Psicológica" = M01901) |>
  rio::export(
    x = _,
    "base/mulheres/base/pns/pns2019_viol_psic_relig.xlsx")


# Violência Física --------------------------------------------------------

svytotal(~C006, 
         design = 
           subset(pns2019_moradorselecionado,
                  viol_fisc == "Sim") , na.rm = T)
 

svyby(formula=~one, 
      
      by=~M01901,
      
      design=
        subset( 
        pns2019_moradorselecionado, 
          
      viol_fisc == "Sim" &
            
      C006 == "Mulher" & c(C008 >= 18 & C008<=130) ),
      
      FUN=svytotal, 
      na.rm=TRUE, 
      vartype=NULL, 
      keep.names = F, 
      row.names=FALSE, 
      keep.var = F) -> base


base |>
  mutate(prop = statistic/sum(statistic)*100 )

pns2019_moradorselecionado |>
  filter(
    C006 == "Mulher",
    viol_fisc == "Sim") |>
  group_by(M01901) |>
  summarise(
    n = survey_total(vartype = NULL) ) |>
  mutate(
    prop = n / sum(n) * 100 ) |>
  rename("Distribuição de Religiosidade em vítimas de Violência Física" = M01901) |>
  rio::export(
    x = _,
    "base/mulheres/base/pns/pns2019_viol_fisc_relig.xlsx")




# Violência Sexual --------------------------------------------------------
 

svytotal(~C006, 
         design = 
           subset(pns2019_moradorselecionado,
                  viol_sex == "Sim") , na.rm = T)


svyby(formula=~one, 
      
      by=~M01901,
      
      design=
        subset( 
          pns2019_moradorselecionado, 
          
          viol_sex == "Sim" &
            
            C006 == "Mulher" & c(C008 >= 18 & C008<=130) ),
      
      FUN=svytotal, 
      na.rm=TRUE, 
      vartype=NULL, 
      keep.names = F, 
      row.names=FALSE, 
      keep.var = F) -> base


base |>
  mutate(prop = statistic/sum(statistic)*100 )

pns2019_moradorselecionado |>
  filter(
    C006 == "Mulher",
    viol_sex == "Sim") |>
  group_by(M01901) |>
  summarise(
    n = survey_total(vartype = NULL) ) |>
  mutate(
    prop = n / sum(n) * 100 ) |>
  rename("Distribuição de Religiosidade em vítimas de violência sexual" = M01901) |>
  rio::export(
    x = _,
    "base/mulheres/base/pns/pns2019_viol_sex_relig.xlsx")




# Qualquer tipo de violência ----------------------------------------------

svytotal(~C006,
         design = subset(pns2019_moradorselecionado,
                         viol_sex == "Sim" | viol_fisc == "Sim" | viol_psic == "Sim"), na.rm = T )



pns2019_moradorselecionado |>
  filter(
    C006 == "Mulher" & 
      (viol_sex == "Sim" | viol_fisc == "Sim" | viol_psic == "Sim") ) |>
  group_by(M01901) |>
  summarise(
    n = survey_total(vartype = NULL) ) |> 
  mutate(
    prop = n / sum(n) * 100 ) |>
  rename("Distribuição de Religiosidade em vítimas de qualquer tipo de violência" = M01901) |>
  rio::export(
    x = _,
    "base/mulheres/base/pns/pns2019_viol_qualquer_relig.xlsx")



