

#Declara a pasta raiz
here::i_am("SINAN_Tuberculose/Rotinas/sinan_tuberculose.R")


# Importando a base -------------------------------------------------------
importar_empilhar_dbc <- function(pasta_dbc) {
  
  # Carregar pacotes necessários
  requireNamespace("read.dbc", quietly = TRUE)
  requireNamespace("data.table", quietly = TRUE)
  requireNamespace("janitor", quietly = TRUE)
  requireNamespace("stringr", quietly = TRUE)
  
  # Lista todos os arquivos .dbc na pasta (recursivamente, se desejar)
  arquivos <- list.files(
    path = pasta_dbc,
    pattern = "\\.dbc$",
    full.names = TRUE,
    recursive = TRUE
  )
  
  if (length(arquivos) == 0) {
    stop("Nenhum arquivo .dbc encontrado")
  }
  
  message("🔹 ", length(arquivos), " arquivos encontrados. Importando...")
  
  # Lê, converte e limpa cada arquivo
  lista_dados <- lapply(arquivos, function(arq) {
    message("   → Lendo: ", basename(arq))
    tmp <- read.dbc::read.dbc(arq)
    data.table::setDT(tmp)
    janitor::clean_names(tmp)
  })
  
  #Empilha todos em um único data.table
  dados_empilhados <- data.table::rbindlist(lista_dados, 
                                            use.names = TRUE, 
                                            fill = TRUE)
  
  message("Importação concluída! Total de linhas: ", nrow(dados_empilhados))
  return(dados_empilhados); beepr::beep()
}


#Realiza a importação e empilhamento
sinan_tub <- importar_empilhar_dbc(pasta_dbc = paste0(dirname(getwd()),"/bases/sinan_tuber/dbc") )
rm(importar_empilhar_dbc); gc()


# Tratamento base SINAN tuberculose -----------------------------------------
library(tidyverse)
library(janitor)

sinan_tub <- 
  
   sinan_tub |> 
         
   #Exclusão de variáveis 100% NA
   select(!c(dt_transrm, cs_flxret, flxrecebi) ) |>  
     
   #Adicionando anos, mes e dia da semana de interesse      
   mutate(
          across(
            .cols = starts_with("dt_"),
            #Adicionando datas
            .fns = list(
              #Ano 
              ano = year,  
              #Mês
              mes = ~ month(.x, label = TRUE, abbr = FALSE),
              #Mês e ano.
              mes_ano = ~floor_date(.x, "month"),
              #Dia da semana
              dw  = ~ wday(.x, label = TRUE, abbr = FALSE)),
            #Nome da variável criada. .fn captura o nome da variável na lista
            .names = "{.fn}_{str_remove(.col, 'dt_')}"),
 
         
    #Variáveis que estsavam sem label.
    #Arquivo tuberculnet.def parace indicar que os labels estão no arquivo sim_nao
    across(.cols =  c( trat_super, doenca_tra, tratsup_at ), 
           .names = "def_{.col}", 
           \(x)
           case_match(x, 
                      "1" ~ "Sim", 
                      "2" ~ "Não", 
                      c("0", "9") ~ "Ignorado",
                      .default = "Missing") |> as_factor() ),
    
    #Variáveis que estsavam sem label.
    #Arquivo tuberculnet.def parace indicar que os labels estão no arquivo sim_nao
    #Institucionalizado - Situação do paciente que se encontra ou não em cárcere
    def_institucio = case_match(institucio,
                              c("0","9") ~ "Ignorado",
                              "1" ~ "Não",
                              "2" ~ "Presídio",
                              "3" ~ "Asilo",
                              "4" ~ "Orfanato",
                              "5" ~ "Hospital Psiquiátrico",
                              "6" ~ "Outro",
                              .default = "Missing") |> as_factor(),

   
   #Variáveis que estsavam sem label. 
   #Arquivo tuberculnet.def parace indicar que os labels estão no arquivo Cuabobt9net.cnv       
   def_situa_9m = case_match(situa_9_m,
                            "0" ~ "Ign/Branco",
                            "1" ~ "Cura",
                            "2" ~ "Abandono",
                            "3" ~ "Óbito por tuberculose",
                            "4" ~ "Óbito por outras causas",
                            "5" ~ "Transferência p/ mesmo município", 
                            "6" ~ "Transferência p/ Outro Município",
                            "7" ~ "Transferência p/ Outra UF",
                            "8" ~ "Transferência p/ Outro País",
                            "9" ~ "Mudança de Esquema",
                            "10" ~ "Mudança de Diagnóstico",
                            "11" ~ "Falência",
                            "12" ~ "Continua em Tratamento",
                            "13" ~ "TB Multirresistente",
                            .default = "Missing") |> as_factor(),
   
   #Variáveis que estsavam sem label. 
   #Arquivo tuberculnet.def parace indicar que os labels estão no arquivo Cuabobt12net.cnv       
   def_situa_12m = case_match(as.character(situa_12_m),
                             "0" ~ "Ign/Branco",
                             "1" ~ "Cura",
                             "2" ~ "Abandono",
                             "3" ~ "Óbito por tuberculose",
                             "4" ~ "Óbito por outras causas",
                             "5" ~ "Transferência p/ mesmo município", 
                             "6" ~ "Transferência p/ Outro Município",
                             "7" ~ "Transferência p/ Outra UF",
                             "8" ~ "Transferência p/ Outro País",
                             "9" ~ "Mudança de Esquema",
                             "10" ~ "Mudança de Diagnóstico",
                             "11" ~ "Continua em Tratamento",
                             .default = "Missing") |> as_factor(),         

   #Variáveis que estsavam sem label. 
   #Arquivo tuberculnet.def parace indicar que os labels estão no arquivo SENSIBIL.CNV
   def_test_sensi = case_match(test_sensi,
                               c("0","9") ~ "Ign/Branco",
                               "1" ~ "Resist Isoniazida",
                               "2" ~ "Resist Rifampicina",
                               "3" ~ "Resist Isoniazida e Rifampicina",
                               "4" ~ "Resist outras drogas 1ªlinha",
                               "5" ~ "Sensível",
                               "6" ~ "Em andamento",
                               "7" ~ "Não realizado",
                               .default = "Missing") |> as_factor(),
                               
   #Variáveis que estsavam sem label. 
   #Arquivo tuberculnet.def parace indicar que os labels estão no arquivo TMR_TB.CNV
   def_test_molec = case_match(test_molec,
                               c("0","9") ~ "Ign/Branco",
                               "1" ~ "Detect sensível rifamp",
                               "2" ~ "Detect resistente rifamp",
                               "3" ~ "Não detectável",
                               "4" ~ "Inconclusivo",
                               "5" ~ "Não realizado",
                              .default = "Missing") |> as_factor(),                            
                               
    #Tipo de notificação
    tp_not = case_when(tp_not == 2 ~ "Individual", 
                       .default = tp_not),
    
    #Criando Variável idade
    idade = case_when(nu_idade_n <= 4000 ~ 0, nu_idade_n > 4000 ~ nu_idade_n - 4000, TRUE ~ NA),
    
    #Escolaridade
    def_cs_escol_n = 
      case_when(cs_escol_n == "0" ~ "Analfabeto",
                cs_escol_n == "1" ~ "1ª a 4ª série incompleta do EF", 
                cs_escol_n == "2" ~ "4ª série completa do EF (antigo 1° grau)",
                cs_escol_n == "3" ~ "5ª à 8ª série incompleta do EF (antigo ginásio ou 1° grau)",
                cs_escol_n == "4" ~ "Ensino fundamental completo (antigo ginásio ou 1° grau)",
                cs_escol_n == "5" ~ "Ensino médio incompleto (antigo colegial ou 2° grau)", 
                cs_escol_n == "6" ~ "Ensino médio completo (antigo colegial ou 2° grau)",
                cs_escol_n == "7" ~ "Educação superior incompleta", 
                cs_escol_n == "8" ~ "Educação superior completa", 
                cs_escol_n == "9" ~ "Ignorado", 
                cs_escol_n == "10" ~ "Não se aplica",
                .default = "Missing") |> 
      #Ordem dos Levels de escolaridade
      fct_relevel(
        c("Analfabeto",
          "1ª a 4ª série incompleta do EF",
          "4ª série completa do EF (antigo 1° grau)",
          "5ª à 8ª série incompleta do EF (antigo ginásio ou 1° grau)",
          "Ensino fundamental completo (antigo ginásio ou 1° grau)",
          "Ensino médio incompleto (antigo colegial ou 2° grau)", 
          "Ensino médio completo (antigo colegial ou 2° grau)",
          "Educação superior incompleta", 
          "Educação superior completa", 
          "Missing", "Ignorado","Não se aplica") ),
    
    #Sexo do Paciente
    def_sexo = case_when(cs_sexo == "M" ~ "Homem", cs_sexo == "F" ~ "Mulher", cs_sexo == "I" ~ "Ignorado",
                         .default = "Missing") |> as_factor(), 
    #Gestante
    def_cs_gestant = case_when(cs_gestant == 1 ~ "1º Trimestre", cs_gestant ==  2 ~ "2º Trimestre",
                               cs_gestant == 3 ~ "3º Trimestre", cs_gestant == 4 ~ "Idade gestacional ignorada",
                               cs_gestant == 5 ~ "Não",cs_gestant == 6 ~ "Não se aplica", cs_gestant == 9 ~"Ignorado",
                               .default = "Missing") |> as_factor(),
    
    #Raça\Cor
    def_cs_raca = case_when(cs_raca == 1 ~ "Branco", cs_raca == 2 ~ "Preto", cs_raca == 3 ~ "Amarelo", 
                        cs_raca == 4 ~ "Pardo", cs_raca == 5 ~ "Indígena", cs_raca == 9 ~ "Ignorado", 
                        .default = "Missing") |> as_factor(),
    
    #Tratamento
    def_tratamento = case_when(tratamento == 1 ~ "Caso Novo", 
                               tratamento == 2 ~ "Recidiva",
                               tratamento == 3 ~ "Reingresso após Abandono",
                               tratamento == 4 ~ "Não sabe",
                               tratamento == 5 ~ "Transferência",
                               tratamento == 6 ~ "Pós-óbito", 
                               .default = "Missing") |> as_factor(),
    #Situação do paciente que se encontra ou não em cárcere
    #institucio
    def_institucio = case_when(institucio == 1 ~ "Não", 
                               institucio == 2 ~ "Presídio",
                               institucio == 3 ~ "Asilo",
                               institucio == 4 ~ "Orfanato",
                               institucio == 5 ~ "Hospital psiquiátrico",
                               institucio == 6 ~ "Outro",
                               institucio == 9 ~ "Ignorado",
                               .default = "Missing") |> as_factor(),
    
    #Resultado do teste tuberculínico:
    def_teste_tube = case_when(teste_tube == 1 ~ "Não reator",  #Não reator (0 - 4mm)
                               teste_tube == 2 ~ "Reator fraco", #Reator fraco (5 - 9mm)
                               teste_tube == 3 ~ "Reator forte", #Reator forte (10 mm ou mais)
                               teste_tube == 4 ~ "Não realizado",
                               .default = "Missing") |> as_factor(),
    
    
    #Resultado da radiografia do tórax por ocasião da notificação
    def_raiox_tora = case_when(raiox_tora == 1 ~ "Suspeito",
                               raiox_tora == 2 ~ "Normal",
                               #opção 3 diz respeito a outras
                               #alterações não compatíveis com a
                               #tuberculose
                               raiox_tora == 3 ~ "Outra Patologia",
                               raiox_tora == 4 ~ "Não realizado",
                               .default = "Missing") |> as_factor(),
    
   #Forma 
   def_forma = case_when(forma == 1 ~ "Pulmonar",
                         forma == 2 ~ "Extrapulmonar",
                         forma == 3 ~ "Pulmonar + Extrapulmonar",
                         .default = "Missing") |> as_factor(),
   
   #Localização extrapulmonar da tuberculose nos casos em que o paciente
   #apresente a forma clínica igual a 2 ou 3
   def_extrapu1_n = case_when(extrapu1_n == 1 ~ "Pleural",
                              extrapu1_n == 2 ~ "Gang. Perif.",
                              extrapu1_n == 3 ~ "Geniturinária",
                              extrapu1_n == 4 ~ "Óssea",
                              extrapu1_n == 5 ~ "Ocular",
                              extrapu1_n == 6 ~ "Miliar",
                              extrapu1_n == 7 ~ "Meningoencefálico",
                              extrapu1_n == 8 ~ "Cutânea",
                              extrapu1_n == 9 ~ "Laringea",
                              extrapu1_n == 10 ~ "Outra",
                              .default = "Missing") |> as_factor(),
   
   #Idem a variável anterior. 
   #Preenchido quando houver mais de uma forma extrapulmonar
   def_extrapu2_n = case_when(extrapu2_n == 1 ~ "Pleural",
                              extrapu2_n == 2 ~ "Gang. Perif.",
                              extrapu2_n == 3 ~ "Geniturinária",
                              extrapu2_n == 4 ~ "Óssea",
                              extrapu2_n == 5 ~ "Ocular",
                              extrapu2_n == 6 ~ "Miliar",
                              extrapu2_n == 7 ~ "Meningoencefálico",
                              extrapu2_n == 8 ~ "Cutânea",
                              extrapu2_n == 9 ~ "Laringea",
                              extrapu2_n == 10 ~ "Outra",
                              .default = "Missing") |> as_factor(), 
   
  #Informar se existem agravos associados à tuberculose por ocasião da notificação
  across(.cols =  c( starts_with("agrav") & !c(agravoutde) ), 
         .names = "def_{.col}", 
         \(x)
          case_match(x, 
                     "1" ~ "Sim", 
                     "2" ~ "Não", 
                     "9" ~ "Ignorado", .default = "Missing") |> as_factor() ), 
  
  #Baciloscopia de escarro (diagnóstico)
  across(.cols = c( starts_with("bacilo") |
  
  #Cultura de escarro              
  c(cultura_es, cultura_ou, hiv),
  
  #Baciloscopia após 6º mês
  bac_apos_6), .names = "def_{.col}", 
  \(x)
  case_match(as.numeric(x), 
             1 ~ "Positiva", 
             2 ~ "Negativa", 
             3 ~ "Não realizada",
             4 ~ "Não se aplica", .default = "Missing") |> as_factor() ),
  
  #Histopatologia - Resultado do exame histopatólogico para diagnóstico de TB
  def_histopatol = case_when(histopatol == 1 ~ "Baar Positivo",
                             histopatol == 2 ~ "Sugestivo de TB",
                             histopatol == 3 ~ "Não sugestivo de TB",
                             histopatol == 4 ~ "Em andamento",
                             histopatol == 5 ~ "Não realizado",
                   .default = "Missing") |> as_factor(),
  #Drogas
  #rifampicin, isoniazida, etambutol, estreptomi, pirazinami, etionamida, outras
  across(.cols = c(rifampicin, isoniazida, etambutol, 
                   estreptomi, pirazinami, etionamida,
                   outras),
         
         .names = "def_{.col}", 
         \(x)
         case_match(as.numeric(x), 
                    1 ~ "Sim", 
                    2 ~ "Não", 
                    
                    .default = "Missing") |> as_factor() ),
  
  #Situação de encerramento (situa_ence)
  def_situa_ence = case_when(situa_ence == 1 ~ "Cura",
                             situa_ence == 2 ~ "Abandono",
                             situa_ence == 3 ~ "Óbito por TB",
                             situa_ence == 4 ~ "Óbito por outras causas",
                             situa_ence == 5 ~ "Transferência",
                             situa_ence == 6 ~ "Mudança de Diagnóstico",
                             situa_ence == 7 ~ "TB-DR",
                             situa_ence == 8 ~ "Mudança de Esquema",
                             situa_ence == 9 ~ "Falência",
                             situa_ence == 10 ~ "Abandono Primário",
                             .default = "Missing") |> as_factor(),
   
   #População privada de liberdade, população de rua, profissionais de saúde, 
   #imigrantes, beneficiário
   across(.cols = c(pop_liber, pop_rua, pop_saude, pop_imig, benef_gov),
  
  .names = "def_{.col}", 
  \(x)
  case_match(as.numeric(x), 
             1 ~ "Sim", 
             2 ~ "Não", 
             9 ~ "Ignorado",
             .default = "Missing") |> as_factor() ),
  
  #Se Transferência
  def_transf = case_when(transf == 1 ~ "Mesmo município",
                         transf == 2 ~ "Município diferente (mesma UF)",
                         transf == 3 ~ "UF diferente",
                         transf == 4 ~ "País diferente",
                         transf == 9 ~ "Ignorado",
                         .default = "Missing") |> as_factor() ); gc()
  

# Regiões, UF e municípios  -----------------------------------------------
#Importação da tabela de municípios
munics <- readxl::read_excel(here::here("Bases Gerais", "munics.xlsx") ) 

#Código das UFs. Utilizado para identificar preenchimento missing.
#Preenchimento com código diferente do informado é considerado missing
c_ufs <- c(11, 12, 13, 14, 15, 16, 17, 21, 22, 23, 24, 25, 26, 27, 28, 29, 31, 32, 33, 35, 41, 42, 43, 50, 51, 52, 53)

sinan_tub <- 
  
  sinan_tub |>
  
  mutate( 
    #Adicionar "Missing" a erros de preenchimento no código das UFs.
    #Código de UF diferente dos presentes em c_ufs (códigos correto das ufs), então missing.
    across( c(sg_uf_not, sg_uf_at, sg_uf, sg_uf_2, uf_transf), ~ case_when(!.x %in% c_ufs ~ "Missing", .default = .x )  |> as_factor() ), 
    

    #sg_uf_ocor = case_when(!sg_uf_ocor %in% c_ufs ~ "Missing", .default = sg_uf_ocor) |> as_factor(),
    #sg_uf_not = case_when(!sg_uf_not %in% c_ufs ~ "Missing", .default = sg_uf_not) |> as_factor(),
    #sg_uf = case_when(!sg_uf %in% c_ufs ~ "Missing", .default = sg_uf) |> as_factor() ) 
    
    #Copiar variáveis com código da UF. 
    #A ideia é utilizar variáveis com código para fazer os joins e utilizar variáveis com label nas tabelas.
    
    #Sigla da Unidade Federativa onde está localizada a unidade
    #de saúde (ou outra fonte notificadora) que realizou a notificação
    uf_not = sg_uf_not,
    
    #UF de notificação atual.
    uf_at  = sg_uf_at,
    
    #Sigla da Unidade Federada de residência do paciente por ocasião da notificação
    uf_resd = sg_uf, 
    
    #UF de residência atual
    uf_resd_at = sg_uf_2,
    
    #UF de transferência
    #uf_transf
    
    #Criando variável com labels das UFs.
    across( c(uf_not, uf_at, uf_resd, uf_resd_at, uf_transf,), ~ 
              recode(., '11' = "Rondônia", '12' ="Acre", '13'= "Amazonas", '14'= "Roraima", '15'= "Pará",'16'= "Amapá", '17'= "Tocantins", 
                     '21'= "Maranhão", '22'= "Piauí", '23'= "Ceará", '24'= "Rio Grande do Norte", '25'= "Paraíba", '26'= "Pernambuco", '27'= "Alagoas", 
                     '28'= "Sergipe", '29' ="Bahia", '31'= "Minas Gerais", '32'= "Espírito Santo", '33'= "Rio de Janeiro", '35'= "São Paulo", 
                     '41'= "Paraná", '42'= "Santa Catarina", '43'= "Rio Grande do Sul", '50'= "Mato Grosso do Sul",'51'= "Mato Grosso", 
                     '52'= "Goiás", '53'= "Distrito Federal", '99' = "CNRAC", 
                     #Matém o missing nas UFs com código errado
                     "Missing" = "Missing", 
                     #Indica algum erro de preenchimento
                     .default = "Erro Preenchimento") |> as_factor(),
   
    #Atribuição dos nomes das UFs      
    .names = "def_{.col}" ),

    #Criando região de residência, ocorrência e notificação
    across( c(def_uf_not, def_uf_at, def_uf_resd,
              def_uf_resd_at, def_uf_transf), ~ case_when(
      #Região desconhecida
      .x == "Missing" ~ "Missing",
      #Região Norte
      .x %in% c("Acre","Amapá","Amazonas","Pará","Rondônia","Roraima", "Tocantins") ~ "Norte",
      #Região Nordeste
      .x %in% c("Alagoas","Bahia","Ceará","Maranhão","Paraíba","Pernambuco","Piauí","Rio Grande do Norte","Sergipe") ~ "Nordeste",
      #Região Centro-Oeste
      .x %in% c("Goiás","Mato Grosso", "Mato Grosso do Sul","Distrito Federal") ~ "Centro Oeste",
      #Região Sudeste
      .x %in% c("Rio de Janeiro","São Paulo","Espírito Santo","Minas Gerais") ~ "Sudeste", TRUE ~ "Sul") |> as_factor(),
      #Nomeando as regiões. Extração do nomes das variáveis de origem.
      .names = "reg{str_sub(.col, start = 4)}"),

#Municípios!
  #Correção de ids com código de regiões administrativas do Distrito Federal.
  #Vou assumir que ids começando em 53 são do Distrito Federal
  across( c(id_municip, id_munic_a, id_mn_resi,id_munic_2), ~
            #Caso id comece em 53, então valor do Distrito Federal 530010
            case_when(str_sub(., 1, 2) == "53" ~ "530010",
                      .default = .) |> as_factor() ), 

  #Alguns códigos de municípios estão com número de caracteres inferior a 6. Errado
  #Estou transformando em NA quando o número de caracteres for inferior a 6.
  across(.cols = c(id_municip, id_munic_a, id_mn_resi, id_munic_2), 
         .fns = ~ case_when(
           nchar(as.character(.x)) < 6 ~ NA_character_,
           #Mantém o valor original se a condição acima for falsa
           .default = as.character(.x) ) ) ) |>
 
  #Reescrever os joins de uma só vez.
  #Mmunicípio onde está localizada a unidade de saúde 
  #(ou outra fonte notificadora) que realizou a notificação.  
  left_join(x = _ , y = select(munics, code_muni, def_munic_not = name_muni, def_reg_not = name_region), 
            by = join_by("id_municip" == "code_muni" ) ) |>
  
  #Código e nome dos municípios do cadastro do IBGE
  left_join(x = _, y = select(munics, code_muni, def_munic_not_at = name_muni, def_reg_not_at = name_region),
            by = join_by("id_munic_a" == "code_muni" ) ) |>
  
  #Código do município de residência do caso notificado.
  left_join(x = _, y = select(munics, code_muni, def_munic_resd = name_muni, def_reg_resd = name_region),
            by = join_by("id_mn_resi" == "code_muni" ) ) |>
  
  #Identificação do município de residência atual
  left_join(x = _, y = select(munics, code_muni, def_munic_resd_at = name_muni, def_reg_resd_at = name_region),
            by = join_by("id_munic_2" == "code_muni" ) ) |> 
   
  #Município de transferência para onde o paciente foi transferido
  left_join(x = _, y = select(munics, code_muni, def_munic_transf = name_muni, def_reg_transf = name_region),
          by = join_by("mun_transf" == "code_muni" ) )  

rm(munics,c_ufs)




# Regiões de saúde --------------------------------------------------------
#Fonte:ftp://ftp.datasus.gov.br/territorio/tabelas
# A base contém variáveis sobre a macroregião de notificação id_regiona e 
# macroregião de residencia id_rg_resi. Essas variáveis parem estar preencidas de maneira incorreta, 
# com códigos que não existem. Estou extraindo as regiões de saúde através dos códigos de município


                            ###Macro Região de Saúde###
#Estou utilizando os códigos dos municípios para elaborar as microregiões de saúde
###Criação de tabela com informação das Macro regiões de sáude, por município
#Tabela cód munic ibge e cód macregsaud
mac_saud <- read.csv(file = here::here("Bases Gerais","10-base_territorial_out25",
                               
                               "rl_municip_macsaud.txt"), sep="") |> 
  
    clean_names() |> rename(cod_munic = co_municip, cod_macsaud = co_macsaud) |> 
#Join. Vou adicionar aos municípios, informações sobre as macro regioes.    
  left_join(x = _, y = 
  
#Tabela com nome das macroregiões
read.csv(file = here::here("Bases Gerais","10-base_territorial_out25",
                           
                           "tb_macsaud.csv"), sep=",") |> clean_names() |> 
 
 select(cod_macsaud = co_macsaud, def_macsaud = ds_nome), 
   
 by = join_by(cod_macsaud) ) |> select(cod_munic,def_macsaud)
  

#Lista das colunas que representam municípios na sua base SINAN
colunas_munic <- c("id_municip", "id_munic_a", "id_mn_resi", "id_munic_2")
sinan_tub <- colunas_munic |> 
  
 reduce(function(data, col_atual) {
    
    # 1. Criamos o sufixo desejado (ex: "municip", "mn_resi")
    sufixo <- str_remove(col_atual, "id_")
    
    # 2. Criamos o nome final da coluna (ex: "def_macsaud_municip")
    nome_final <- paste0("def_macsaud_", sufixo)
    
    data |> 
      left_join(
        mac_saud |> mutate(cod_munic = cod_munic |> as.character() ), 
        by = setNames("cod_munic", col_atual)
      ) |> 
      # 3. Renomeamos a coluna recém-chegada para o padrão escolhido
      rename(!!nome_final := def_macsaud)
    
  }, .init = sinan_tub); gc()

rm(list = setdiff(ls(),"sinan_tub") )

                ###Região de Saúde###
#Estou utilizando os códigos dos municípios para elaborar as regiões de saúde
#Tabela com as regiões de saúde, por município.
reg_saud <- read.csv(file = here::here("Bases Gerais","10-base_territorial_out25",
                                       
                                       "rl_municip_regsaud.txt"), sep="") |> 
  
  clean_names() |> rename(cod_munic = co_municip, cod_regsaud = co_regsaud) |> 
  #Join. Vou adicionar aos municípios, informações sobre as macro regioes.    
  left_join(x = _, y = 
              
              #Tabela com nome das macroregiões
              read.csv(file = here::here("Bases Gerais","10-base_territorial_out25",
                                         
                                         "tb_regsaud.csv"), sep=",") |> clean_names() |> 
              
              select(cod_regsaud = regsaud, def_regsaud = ds_nome), 
            
            by = join_by(cod_regsaud) ) |> select(cod_munic,def_regsaud) 

  
#Lista das colunas que representam municípios na sua base SINAN
colunas_munic <- c("id_municip", "id_munic_a", "id_mn_resi", "id_munic_2")
sinan_tub <- colunas_munic |> 
  
  reduce(function(data, col_atual) {
    
    # 1. Criamos o sufixo desejado (ex: "municip", "mn_resi")
    sufixo <- str_remove(col_atual, "id_")
    
    # 2. Criamos o nome final da coluna (ex: "def_macsaud_municip")
    nome_final <- paste0("def_regsaud_", sufixo)
    
    data |> 
      left_join(
        reg_saud |> mutate(cod_munic = cod_munic |> as.character() ), 
        by = setNames("cod_munic", col_atual)
      ) |> 
      # 3. Renomeamos a coluna recém-chegada para o padrão escolhido
      rename(!!nome_final := def_regsaud)
    
  }, .init = sinan_tub)

rm(list = setdiff(ls(),"sinan_tub") )



#Salva na pasta RData do sinan tuberculose
save.image( paste0(dirname(getwd()),"/bases/sinan_tuber/rdata/sinan_tuber_14_24.RData") )



#Regional de saúde onde está localizado o município da
#unidade de saúde ou outra fonte notificadora
id_regiona 

#Regional de saúde onde está localizado o município de residência 
#do paciente por ocasião da notificação
id_rg_resi

#Notificação
sg_uf_not
id_municip  

#Residência
sg_uf  
id_mn_resi  

#Identificação do município de residência atual
id_munic_2

#Município de notificação atual
id_munic_a

#Transferência
mun_transf #Município para onde o paiente foi transferido.