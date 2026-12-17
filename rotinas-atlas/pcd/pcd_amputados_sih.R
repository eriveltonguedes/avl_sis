library(duckplyr)

con <- DBI::dbConnect(duckdb::duckdb(),
                      dbdir = paste0(dirname(getwd()),"/bases/sih/duckdb/sih_2008_2025.duckdb"), #Nome do database que armazena o SIH
                      read_only = FALSE)
DBI::dbListTables(con)
data <- 
  tbl(con, "sih")
# 
# DBI::dbDisconnect(con) ; gc()
# rm(list = ls()); gc()

year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)


year <- c(2010:2025)


data |>
  filter(ano_inter %in% year ) |>
  #Pegar primeira letra do diagnóstico principal. E utilizar o filtro dos caps XIX e XX
  mutate(causa_letra_dig_pri = substr(diag_princ,1,1) ) |> 
  #Mantém caps XIX e XX na variável diagnóstico principal.
  #Diag secundário com cap XIX ou XX é excluído, seguindo a descrição do manual.
  filter(causa_letra_dig_pri %in% c("S","T","V", "W", "X", "Y") ) |>
  #Criar variável CID10 Causa externa.
  mutate(cid_externa = case_when(
    #Quando diag_princ for cap XX, então cid10 da causa externa externa é o diag_princ
    causa_letra_dig_pri %in% c("V", "W", "X", "Y") ~ diag_princ, 
    #Quando diag_princ for cap XIX e o primeiro diagnóstico secundário for cap XX
    #então a cid10 da causa externa é o primeiro diagnóstico secundário.
    causa_letra_dig_pri %in% c("S","T") & substr(diagsec1,1,1) %in% c("V", "W", "X", "Y") ~ diagsec1,
    #O primeiro diagnóstico secundário não é cap XX. Então a cid10 da causa externa é o diag_princ
    .default = diag_princ) ) |>
  
  #Na variável causa externa, mantendo somente AIHs com cid10_externa no capítulo XX.
  filter(substr(cid_externa,1,1) %in% c("V", "W", "X", "Y") ) |>
  #Elimina variável não utilizada
  select(!c(causa_letra_dig_pri) ) |> 
  
  collect() |>
  
  #Intenção, instrumento e local do incidente
  mutate(
    #Causa e loca do óbito.
    causa_letra = substr(cid_externa,1,1),
    causa_num = as.numeric(substr(cid_externa,2,3)),
    local_obito = as.numeric(substr(cid_externa,4,4)),
    #Intenção
    intencao = case_when(
      ###acidente(==1)
      #acidente-envenenamento
      (causa_letra  == "X" & causa_num > 39 & causa_num < 50)  |
        #acidente-enforcamento
        (causa_letra  == "W" & causa_num > 74 & causa_num < 77) | #/*Certo*/
        #acidente-afogamento
        (causa_letra  == "W" & causa_num > 64 & causa_num < 75) | #/*Certo*/
        #acidente-impacto /*Queda*/
        (causa_letra  == "W" & causa_num < 25 | 
           causa_letra  == "W" & causa_num >26 & causa_num < 32 | 
           causa_letra  == "W" & causa_num >34 & causa_num < 44 | 
           causa_letra  == "W" & causa_num == 49) |
        #acidente-fogo
        (causa_letra  == "X" & causa_num < 10) | 
        #acidente-contundente
        (causa_letra  == "W" & causa_num == 51 | causa_letra  == "W" & causa_num == 50) |
        #acidente-veiculo
        (causa_letra  == "V" &  causa_num > 0) | # /*Certo*/
        #acidente-PAF
        (causa_letra  == "W" & causa_num > 31 & causa_num < 35)  | #/*Estava em Indeterminado*/
        #Acidente - Perfurante   
        (causa_letra  == "W" & causa_num > 24 & causa_num < 27)  | #/*Estava em Indeterminado*/
        #Acidente - Desconhecido /*X:59 ? acidentes não especificados e pode contem homicídio mal registrado, visto no artigo sobre qualidade da declaração de óbito em SP.*/
        (causa_letra  == "X" & causa_num > 57 & causa_num < 60) ~ "Acidente", #/*Categoria inseriada, x58-x59 estavam em intencao outros.*/
      
      ##Sucidídio
      #suicidio-envenenamento
      (causa_letra  == "X" & causa_num > 59 & causa_num < 70) | # /*Certo*/
        #suicidio-enforcamento
        (causa_letra  == "X" & causa_num == 70) | # /*Certo*/
        #suicidio-afogamento
        (causa_letra  == "X" & causa_num == 71) | #/*Certo*/
        #suicidio-PAF
        (causa_letra  == "X" & causa_num > 71 & causa_num < 75) | # /*Certo*/
        #suicidio-impacto/veículo
        (causa_letra  == "X" & causa_num == 75 | causa_letra  == "X" & causa_num > 79 & causa_num < 83) | #/*Certo*/
        #suicidio-fogo
        (causa_letra  == "X" & causa_num > 75 & causa_num < 78) | # /*Certo*/
        #suicidio-perfurante
        (causa_letra  == "X" & causa_num ==78)  | #/*Certo*/
        #suicidio-contundente
        (causa_letra  == "X" & causa_num ==79) | #/*Certo*/
        #suicidio-desconhecido
        (causa_letra  == "X" & causa_num > 82 & causa_num < 85) ~ "Suicídio",
      
      ##homicidio (==3)
      #homicidio-envenenamento
      (causa_letra  == "X" & causa_num > 84 & causa_num < 91) | # /*Certo*/
        #homicidio-enforcamento
        (causa_letra  == "X" & causa_num == 91) | #/*Certo*/
        #homicidio-afogamento
        (causa_letra  == "X" & causa_num == 92) | #/*Certo*/
        #homicidio-PAF
        (causa_letra  == "X" & causa_num > 92 & causa_num < 96) | #/*Certo*/
        #homicidio-impacto/Veículo
        (causa_letra  == "X" & causa_num == 96 | 
           causa_letra  == "Y" & causa_num > 0 & causa_num < 04) | #/*Veículo aqui*/
        #homicidio-fogo
        (causa_letra  == "X" & causa_num > 96 & causa_num < 99) | # /*Certo*/
        #homicidio-perfurante
        (causa_letra  == "X" & causa_num == 99) | #/*Certo*/
        #homicidio-contundente
        (causa_letra  == "Y" & causa_num == 0 | 
           causa_letra  == "Y" & causa_num > 03 & causa_num < 06) | # /*Certo*/
        #homicidio-desconhecido
        (causa_letra  == "Y" & causa_num > 05 & causa_num < 10) ~ "Homicídio",
      
      #indeterminado (==4)
      #indeterminado-envenenamento
      (causa_letra  == "Y" & causa_num > 09 & causa_num < 20) | #/*Certo*/
        #indeterminado-enforcamento
        (causa_letra  == "Y" & causa_num == 20) | #/*Certo*/
        #indeterminado-afogamento
        (causa_letra  == "Y" & causa_num == 21) | #/*Certo*/
        #indeterminado-PAF
        (causa_letra  == "Y" & causa_num > 21 & causa_num < 25) | 
        #indeterminado-impacto/Ve?culo
        (causa_letra  == "Y" & causa_num == 25 | causa_letra  == "Y" & causa_num == 30 | 
           causa_letra  == "Y" & causa_num == 31 | causa_letra  == "Y" & causa_num == 32) | #/*Ve?culo aqui*/
        #indeterminado-fogo
        (causa_letra  == "Y" & causa_num > 25 & causa_num < 28) | #/*Certo*/
        #indeterminado-perfurante
        (causa_letra  == "Y" & causa_num == 28) | #/*| causa_letra  == "W" & causa_num > 24 & causa_num < 27 Foi para Acidente perfurante*/
        #indeterminado-contundente
        (causa_letra  == "Y" & causa_num == 29) | #/*Certo*/
        #indeterminado-desconhecido
        causa_letra  == "Y" & causa_num > 32 & causa_num < 35 ~ "Indeterminado", 
      
      #h_legal (==6) interven??es legais e execuexecu??eses legais. Essa categoria n?o entrar? no Mlogit, ? apenas para validar o total de ?bitos
      causa_letra  == "Y" & causa_num == 35 | causa_letra  == "Y" & causa_num == 36 ~ "h_legal",
      
      #outros (==7) Essa categoria nao entrara no Mlogit, ? apenas para validar o total de ?bitos
      #/*Penetra??o de corpo estranho no ou atrav?s de olho ou orif?cio natural + Penetra??o de corpo ou objeto estranho atrav?s da pele + Contato com agulha hipod?rmica*/
      causa_letra  == "W" & causa_num > 43 & causa_num < 47  | 
        #/* Esmagado, empurrado ou pisoteado por multid?o ou debandada em massa de pessoas + ... + Afogamento e submers?o durante banho em banheira*/
        causa_letra  == "W" & causa_num > 51 & causa_num < 66  |
        #/* Risco a respira??o devido a desmoronamento, queda de terra e de outras subst?ncias + ... + Exposi??o ? corrente el?trica, ? radia??o e ?s temperaturas e press?es extremas do ambiente*/ 
        causa_letra  == "W" & causa_num > 76  | 
        #/*Contato com uma fonte de calor ou com subst?ncias quentes + Contato com animais e plantas venenosos + Exposi??o ?s for?as da natureza*/
        causa_letra  == "X" & causa_num > 09 & causa_num < 40 | 
        #/*X:59 ? acidentes n?o especificados e pode contem homic?dio mal registrado, visto no artigo sobre qualidade da declara??o de ?bito em SP.*/
        #/*x58-x59 foi para acidente de instrumento desconhecido*/
        #/*Excesso de esfor?os, viagens e priva??es + Exposi??o acidental a outros fatores e aos n?o especificados - */
        causa_letra  == "X" & causa_num > 49 & causa_num < 60 | 
        #/*Excesso de esfor?os, viagens e priva??es*/
        causa_letra  == "X" & causa_num > 49 & causa_num < 58 | 
        #/*Complica??es de assist?ncia m?dica e cir?rgica + ... + Seq?elas de causas externas de morbidade e de mortalidade*/
        causa_letra  == "Y" & causa_num > 39 & causa_num < 90 ~ "Outros"), 
    
    
    ###Instrumento (Dicion?rio: 1=Envenenamento; 2=Enforcamento; 3=Afogamento; 4=PAF; 5=Impacto; 6=Fogo; 7=Perfurante; 8=Contundente; 9=Desconhecido; 10=veiculo)
    instrumento = case_when(
      #Envenenamento (==1) 
      causa_letra  == "X" & causa_num > 39  & causa_num < 50 | # /*Acidente envenenamento*/
        causa_letra  == "X" & causa_num > 59 & causa_num < 70 |  #/*Self harm envenenamento*/
        causa_letra  == "X" & causa_num > 84 & causa_num < 91 |  #/*Ag. envenenamento*/
        causa_letra  == "Y" & causa_num > 09 & causa_num < 20 ~ "Envenenamento",       #/*Ind. envenenamento*/
      
      #Enforcamento (==2) Tudo Certo
      causa_letra  == "W" & causa_num > 74 & causa_num < 77 |  #/*Acidente enforcamento*/
        causa_letra  == "X" & causa_num == 70 |  #/*Self harm enforcamento*/
        causa_letra  == "X" & causa_num == 91 |  #/*Ag. enforcamento*/
        causa_letra  == "Y" & causa_num == 20 ~ "Enforcamento", #/*Ind. Enforcamento*/ 
      
      
      #Afogamento (==3) Por que afogamento de intencao outros? (Categoria Sequelas?)
      causa_letra  == "W" & causa_num > 64 & causa_num < 75 | # /*Acidente afogamento*/
        causa_letra  == "X" & causa_num == 71 |  # /*Self harm afogamento*/
        causa_letra  == "X" & causa_num == 92 |  # /Ag. afogamento*/
        causa_letra  == "Y" & causa_num == 21 ~ "Afogamento", # /*Ind. afogamento*/
      
      #PAF (==4) - N?o tem acidente por arma de fogo
      causa_letra  == "W" & causa_num > 31 & causa_num < 35 | #Acidente - PAF*/
        causa_letra  == "X" & causa_num > 71 & causa_num < 75 |  #/*Self harm - PAF*/
        causa_letra  == "X" & causa_num > 92 & causa_num < 96 |  #/*ag. - PAF*/
        causa_letra  == "Y" & causa_num > 21 & causa_num < 25 |  #/*Ind. - PAF*/
        causa_letra  == "Y" & causa_num ==35 &  local_obito == 0 ~ "PAF",  #/*h_legal - PAF*/
      #causa_letra  == "Y" & causa_num ==35 &  local_obito == 1 - Foi para instrumento fogo
      
      #Impacto (==5) - Olhar acidente impacto
      causa_letra  == "W" & causa_num < 25 | # /Acidente: Queda de altura + atingido por objeto + esmagado por objeto*/ 
        causa_letra  == "W" & causa_num >26 & causa_num < 32 |  #/*2Acidente: Contato com objetos*/ 
        causa_letra  == "W" & causa_num >34 & causa_num < 44 |  #/*3Acidente: Explos?o + fogos + Exposi??o a jato press?o, barulho e vibra??o*/ 
        causa_letra  == "W" & causa_num ==49 |  #/*Acidente: Exposi??o for?a mec indeterminada.*/ 
        causa_letra  == "X" & causa_num == 75 |  #/*Self harm: Explos?o*/ 
        causa_letra  == "X" & causa_num > 79 & causa_num < 82 |  #/*Self harm: Queda + deitar na frente de objeto movendo.*/ 
        causa_letra  == "X" & causa_num ==96 |  #/*Agress?o mat explossivo*/ 
        causa_letra  == "Y" & causa_num > 0 & causa_num < 03 |  #/*Ag. empurado de altura + colocado na frente de objeto movendo.*/ 
        causa_letra  == "Y" & causa_num == 25 |  #/*Ind. Explos?o*/ 
        causa_letra  == "Y" & causa_num == 30 |  #/*Ind. Queda altura indet*/ 
        causa_letra  == "Y" & causa_num == 31 ~ "Impacto",  #/*Ind. Queda + deitar na frente de objeto movendo indet.*/
      
      #Fogo (==6) 
      causa_letra  == "X" & causa_num < 10 |  #/*Acidente Exposi??o a fuma?a, fogo e chamas*/  
        causa_letra  == "X" & causa_num > 75 & causa_num < 78 |  #/*Self harm de fuma?a, fogo, chamas, vapor*/ 
        causa_letra  == "X" & causa_num > 96 & causa_num < 99 |  #/*Ag. de fuma?a, fogo, chamas, vapor */ 
        causa_letra  == "Y" & causa_num > 25 & causa_num < 28 |  #/*Ind. de fuma?a, fogo, chamas, vapor */ 
        causa_letra  == "Y" & causa_num == 35 & local_obito ==2 |  #/*h_legal involvendo fuma?a*/
        causa_letra  == "Y" & causa_num ==35 &  local_obito == 1 ~ "Fogo", # /*h_legal involvendo explos?o*/
      
      #Perfurante (==7) 
      causa_letra  == "X" & causa_num ==78 |  #/*self objeto afiado*/ 
        causa_letra  == "X" & causa_num ==99 |  #/*ag. objeto afiado*/ 
        causa_letra  == "Y" & causa_num ==28 |  #/*Ind. objeto afiado*/ 
        causa_letra  == "W" & causa_num > 24 & causa_num < 27 |  #/*Acidente objeto afiado. Estava indo para indeterminado*/ 
        causa_letra  == "Y" & causa_num == 35 & local_obito ==4 ~ "Perfurante", #/*h_legal objeto afiado*/
      
      #Contundente (==8) 
      causa_letra  == "W" & causa_num ==51 |  #/*Acidente - Colis?o entre duas pessoas*/ 
        causa_letra  == "X" & causa_num ==79 |  #/*self por objeto contundente*/ 
        causa_letra  == "Y" & causa_num ==0 |  #/*ag. por objeto contundente*/ 
        causa_letra  == "Y" & causa_num > 03 & causa_num < 06 |  #/*Ag. por meio de for?a corporal + Ag. sexual por meio de for?a f?sica*/ 
        causa_letra  == "W" & causa_num == 50 |  #/*Acidente - Golpe, pancada, ponta p?*/
        causa_letra  == "Y" & causa_num == 29 |  #/*Ind. Objento contundente*/ 
        causa_letra  == "Y" & causa_num == 35 & local_obito ==3 ~ "Contundente", #/*h_legal objeto contundente*/ 
      
      #Desconhecido (==9) A segunga categoria contém negligência que não é desconhecida. Cadê acidente
      causa_letra  == "X" & causa_num > 82 & causa_num < 85 |  #/*self. Outros meios especificados + self outros meios n?o especificados*/
        causa_letra  == "Y" & causa_num > 05 & causa_num < 10 |  #/*Ag. Neglig?ncia + Ag. Outros maus tratos + Ag. Outros meios especificados + Ag. outros meios n?o especificados*/
        causa_letra  == "Y" & causa_num > 32 & causa_num < 35 |  #/*Ind. Outros fatos ou eventos espcificados + fatos ou eventos n?o espcificados*/
        causa_letra  == "Y" & causa_num == 35 & local_obito ==5 |  #/*h_legal Execu??o legal - N?o ? desconhecido, mas deve ser zero. Pena de morte*/
        causa_letra  == "Y" & causa_num == 35 & local_obito == 6 |  #/*h_legal Execu??o legal por outros meios especificados - N?o ? desconhecido, mas deve ser zero. Pena de morte*/
        causa_letra  == "Y" & causa_num == 35 & local_obito ==7 |  #/*h_legal Execu??o legal por meios n?o especificados - N?o ? desconhecido, mas deve ser zero. Pena de morte*/
        causa_letra  == "Y" & causa_num == 36 | # /*Opera??es de guerra*/
        causa_letra  == "X" & causa_num > 57 & causa_num < 60 ~ "Desconhecido", #/*Acidente instrumento desconhecido. Categoria inseriada, não estava na rotina.*/
      
      
      #veículo (==10) 1.Acidente 2.Homicídio (y03, impacto) , 3.Indeterminado (y32,impacto) 4.Suicídio(x82,impacto)
      causa_letra  == "V" & causa_num > 0 | causa_letra  == "Y" & causa_num == 03 | 
      causa_letra  == "Y" & causa_num == 32 | causa_letra  == "X" & causa_num == 82 ~ "Veículo")  ) -> base

methods_restore()


load("G:/gab_lins/Projetos/bases/sih/Rdata/sih_externo.RData")
library(tidyverse)
library(janitor)

base |>
  mutate(
  acid_trans = case_when(causa_letra == "V" & causa_num %in% c(0:89) ~ "Sim",
                        .default = "Não"),
  #Definições de sinistro terrestre
  def_acid_trans = 
        case_when(
        #V01-V09 Pedestre traumatizado em um acidente de transporte
        causa_letra == "V" & causa_num %in% c(0:9) ~   "Pedestre",
        #V10-V19 Ciclista traumatizado em um acidente de transporte
        causa_letra == "V" & causa_num %in% c(10:19) ~ "Ciclista",
        #V20-V29 Motociclista traumatizado em um acidente de transporte
        causa_letra == "V" & causa_num %in% c(20:29) ~ "Motociclista",
        #V30-V39 Ocupante de triciclo motorizado traumatizado em um acidente de transporte
        causa_letra == "V" & causa_num %in% c(30:39) ~ "Ocupante de Triciclo motorizado",
        #V40-V49 Ocupante de um automóvel traumatizado em um acidente de transporte
        causa_letra == "V" & causa_num %in% c(40:49) ~ "Ocupante de um automóvel",
        #V50-V59 Ocupante de uma caminhonete traumatizado em um acidente de transporte
        causa_letra == "V" & causa_num %in% c(50:59) ~ "Ocupante de uma caminhonete",
        #V60-V69 Ocupante de um veículo de transporte pesado traumatizado em um acidente de transporte
        causa_letra == "V" & causa_num %in% c(60:69) ~ "Ocupante de um veículo de transporte pesado",
        #V70-V79 Ocupante de um ônibus traumatizado em um acidente de transporte
        causa_letra == "V" & causa_num %in% c(70:79) ~ "Ocupante de um ônibus",
        #V80-V89 Outros acidentes de transporte terrestre
        causa_letra == "V" & causa_num %in% c(80:89) ~ "Outros acidentes de transporte terrestre",
        .default = "Não sinistro terrestre") ) -> base
  

cod_procs <- c(
  #Procedimentos envolvendo amputação
  "407020012", "407020020", "408020016", "408020024", "408020296",
  "408050012", "408050020", "408050330", "408060042", "408060425",
  "409050016", "409060020", "412010135", "416010016", "416010229",
  "416050018", "416060013", "416090010", "416090028", "701020393",
  "701020431", "701020466", "701020520", "701020555", "701020563",
  #Artrodese Occipto-Cervical (C2, C3, C4, C5, C7)
  "408030178", "408030186", "408030194", "408030224", "408030208"
  #Artrodese Cervical Anterior C1-C2 Via Trans-Oral / Extra-Oral
  "408030089",
  #Artrodese Cervical Posterior C1-C2
  "408030127")

#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)

base |>
  filter(cod_proc_rea %in% cod_procs) |>
  pull(def_proc_rea) |> unique()


base |>
  filter(cod_proc_rea %in% cod_procs & acid_trans == "Sim") |> #collect() |>
  janitor::tabyl(def_uf_resd,ano_inter) |> adorn_totals(where = c("row"), name = "Brasil") %>%
  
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
  mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ",")))  %>%
  #Nota de rodapé
  add_row(
    def_uf_resd = "Fonte: Sistema de Informações Hospitalares do SUS (SIH/SUS). Elaboração: Diest/Ipea e FBSP. Nota: As internações por acidente de transporte são aquelas cujo diagnóstico principal corresponde às seguintes CIDs-10: V01-V99 Acidentes de transporte. Incluimos na contagem todos os procedimentos onde houve amputação, além de Artrodese Occipto-Cervical (C2, C3, C4, C5, C7), Artrodese Cervical Anterior C1-C2 Via Trans-Oral / Extra-Oral e Artrodese Cervical Posterior C1-C2.") |>  
  as_tibble() |>
  # #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Internações por acidentes de transporte com desfecho em amputação, por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x = _ ,"base/pcd/base/n_internacoes_amputs.xlsx")


#Procedimentos acidente de transporte
base |>
  filter(acid_trans == "Sim") |>
  count(cod_proc_rea, def_proc_rea, sort = TRUE) |> 
  rio::export(x = _, "proc_acid_trans.xlsx")
  

base |>
  filter(acid_trans == "Sim" & cod_proc_rea %in% cod_procs ) |>
  count(cod_proc_rea, def_proc_rea, sort = TRUE) |> view()



base |>
  filter(intencao %in% c("Homicídio","h_legal") & instrumento == "PAF" & cod_proc_rea %in% cod_procs) |>
  count(ano_inter) |> 
  summarise(x = sum(n))




# Sequelas por sinistro terrestre -----------------------------------------

base |>
  
  mutate(def_uf_resd = def_uf_resd |> as_factor() ) |>
  
  filter(
  #Sequelas de acidente de transporte   
  str_detect(cid_externa, "Y85|Y850|Y859") & 
  #Procedimentos de amputação         
  cod_proc_rea %in% cod_procs) |>
  
  
  janitor::tabyl(def_uf_resd,ano_inter, show_na = TRUE, show_missing_levels = TRUE) |> adorn_totals(where = c("row"), name = "Brasil")  %>% 
  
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
  mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ",")))  %>%
  #Nota de rodapé
  add_row(
    def_uf_resd = "Fonte: Sistema de Informações Hospitalares do SUS (SIH/SUS). Elaboração: Diest/Ipea e FBSP. Nota: O número de internações por sequelas de acidente de transporte e cujo procedimento realizado está assossiado a amputação foi obtido pela soma das seguintes CIDs 10: Y85, Y85.0 e Y85.9 Seqüelas de acidentes de transporte") |>  
  as_tibble() |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Internações por sequelas de acidentes de transporte com desfecho em amputação, por UF {min(year)}–{max(year)}") ) |>                          
  #Exportando tabela.
  rio::export(x = _ ,"base/pcd/base/n_internacoes_sequelas_amputs.xlsx")







