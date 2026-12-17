
# Gráfico Evolução PCD ------------------------------------------------------------
# library(tidyverse)
# library(janitor)
# 
# here::i_am("Rotinas/pcd/pcd_atlas_2026_sinan_transtorno.R")
# #Carrgando base SINAN Violência
# load(paste0(dirname(getwd()),"/bases/sinan_violencia/sinan_14_24_transtorno.Rdata") )
# 
# 
# #Notificações deficiência auditiva
# sinan %>% filter(def_auditi == "Sim" & grupo_viol!="Autoprovocada") %>%
#   count(ano_not, name = "Auditiva") |>
# 
#   left_join(x = _, y =
# 
# 
# #Notificações deficiência Física
# sinan %>% filter(def_fisica == "Sim" & grupo_viol!="Autoprovocada") %>%
#   count(ano_not, name = "Física"), by = join_by("ano_not") ) |>
# 
#   left_join(x = _, y =
# 
# #Notificações deficiência Intelectual
# sinan %>% filter(def_mental == "Sim" & grupo_viol!="Autoprovocada") %>%
#   count(ano_not, name = "Intelectual"), by = c("ano_not") ) |>
# 
#   left_join(x = _, y =
# 
# #Notificações deficiência Visual
# sinan %>% filter(def_visual == "Sim" & grupo_viol!="Autoprovocada") %>%
#   count(ano_not, name = "Visual"), by = join_by("ano_not") ) |>
# 
#   pivot_longer(cols = !c(ano_not), names_to = "def", values_to = "value", names_transform = list(def = as_factor)) -> base
# 
# 
# base |>
#   #Gráfico
#   ggplot() +
#   geom_line(aes(x = ano_not, y = value, color = def, group = def) ) +
# 
#   geom_point(aes(x = ano_not, y = value, color = def) ) +
# 
#   ggrepel::geom_text_repel(aes(x = ano_not, y = value, label = value,
#                                color = def ), seed = 747,
#                            show.legend = FALSE, force = 10 ) +
# 
#   scale_y_continuous(breaks = seq(1000,6000,1000) ) +
# 
#   guides(color = guide_legend(position = "inside", nrow = 2)) +
#   theme(legend.position.inside = c(0.2,0.8),
#         axis.text.x=element_text(size=10),axis.text.y=element_text(size=10),
#         axis.title.x=element_text(size=5.75),axis.title.y=element_text(size=7),
#         legend.text = element_text(size = 10,face="bold"),
#         legend.key = element_rect(fill = "transparent", colour = NA),
#         legend.background = element_rect(fill = "transparent", colour = NA) ) +
#   labs(x = "", y = "", color = "")
# 
# ggsave(filename ="base/pcd/figuras/evolucao_defs.bmp",width = 8,height = 5,device='bmp', dpi=150)
# ggsave(filename ="base/pcd/figuras/evolucao_defs.eps",width = 8,height = 5,device='bmp', dpi=150)


# Gráfico evolução PCD tipodef -------------------------------------------------
library(tidyverse)
library(janitor)

here::i_am("Rotinas/pcd/pcd_atlas_2026_sinan_transtorno.R")
#Carrgando base SINAN Violência
load(paste0(dirname(getwd()),"/bases/sinan_violencia/sinan_14_24_transtorno.Rdata") )


sinan |>
  filter(def == "Sim" & 
        grupo_viol!="Autoprovocada") |>
  
  mutate(tipodef = fct_na_value_to_level(tipodef, level = "Missing") )  |>
  
  count(ano_not, tipodef) |>
  
  ggplot() +
  
  geom_line(aes(x= ano_not, y= n, color = tipodef, group = tipodef) ) +
  
  geom_point(aes(x = ano_not, y = n, color = tipodef) ) +
  
  ggrepel::geom_text_repel(aes(x = ano_not, y = n, label = format(n, big.mark = ".", decimal.mark = ","),
                            color = tipodef ), seed = 747, size = 3.5,
                           show.legend = FALSE, force = 10 ) +
  
  scale_y_continuous(labels = scales::label_number() ) +
  
  guides(color = guide_legend(position = "inside", nrow = 2)) +
  theme(legend.position.inside = c(0.3,0.8),
        axis.text.x=element_text(size=8), axis.text.y=element_text(size=10),
        axis.title.x=element_text(size=5.75), axis.title.y=element_text(size=7),
        legend.text = element_text(size = 10,face="bold"),
        legend.key = element_rect(fill = "transparent", colour = NA),
        legend.background = element_rect(fill = "transparent", colour = NA) ) +
  labs(x = "", y = "", color = "")

ggsave(filename ="base/pcd/figuras/evolucao_tipodefs.bmp",width = 10,height = 7,device='bmp', dpi=150)
ggsave(filename ="base/pcd/figuras/evolucao_tipodefs.eps",width = 10,height = 7,device='bmp', dpi=150)


# Tabelas para mapa pcd  ---------------------------------------------------
library(tidyverse)
library(janitor)

#Declarando pasta raiz
here::i_am("Rotinas/pcd/pcd_atlas_2026_sinan_transtorno.R")
#Importando base SINAN antiga.
load(paste0(dirname(getwd()),"/bases/sinan_violencia/sinan_14_24_transtorno.Rdata") )
#Último ano disponível
year <-  as.integer(format(Sys.Date(), "%Y")) - 2


#### Base das contagens de notificações, por UF de residência.
#Notificações deficiência auditiva
sinan %>% 
  filter(def_auditi == "Sim" & grupo_viol!="Autoprovocada" & ano_not == year) %>%
  count(sg_uf, name = "n_audt") |>  
  
  #Deficiência física
  left_join(x = _ , y = sinan |> 
              filter(def_fisica == "Sim" & grupo_viol!="Autoprovocada" & ano_not == year) |>
              count(sg_uf, name = "n_fisica"), by = join_by("sg_uf") ) |>
  
  #Deficiência Intelectual
  left_join(x = _ , y = sinan |> 
              filter(def_mental == "Sim" & grupo_viol!="Autoprovocada" & ano_not == year) |>
              count(sg_uf, name = "n_intelc"), by = join_by("sg_uf") ) |>
  
  #Deficiência visual
  left_join(x = _ , y = sinan |> 
              filter(def_visual == "Sim" & grupo_viol!="Autoprovocada" &  ano_not == year) |>
              count(sg_uf,  name = "n_visual"), by = join_by("sg_uf") ) |> as_tibble() |>
  
  #Inclusão do código das UFs
  #Incluindo código das UFs
  mutate(cod_ibge = recode(sg_uf, "Rondônia" = 11,"Acre" = 12, "Amazonas" = 13, "Roraima" = 14, "Pará" = 15, "Amapá" = 16,
                           "Maranhão" = 21, "Piauí" = 22, "Ceará" = 23, "Rio Grande do Norte" = 24, "Paraíba" = 25, 
                           "Pernambuco" = 26, "Alagoas" = 27, "Sergipe" = 28, "Bahia" = 29, "Minas Gerais" = 31,
                           "Espírito Santo" = 32, "Rio de Janeiro" = 33, "São Paulo" = 35, "Paraná" = 41, "Santa Catarina" = 42,
                           "Rio Grande do Sul" = 43, "Mato Grosso do Sul" = 50, "Mato Grosso" = 51, "Goiás" = 52,
                           "Distrito Federal" = 53, "Tocantins" = 17) ) |> relocate(cod_ibge, .before = sg_uf) |>
  #Eliminação de UF de residência missing
  filter(!is.na(sg_uf) ) |>
  rename(uf_resd = sg_uf) -> base


#Importando a população PNADc
pop_pnadc <- 
  readxl::read_excel(paste0(dirname(getwd()),"/bases/populacao/Pop_Geral_UFs_PNADc.xlsx") , 
                     #ler a útlima sheet                   
                     sheet = tail(readxl::excel_sheets(paste0(dirname(getwd()),"/bases/populacao/Pop_Geral_UFs_PNADc.xlsx") ), 1) ) |> 
  #Mantém Variáveis de interesse
  select(uf_resd = UF, pop_pnadc = Pop) |>
  #Tratamento base com população PNADc
  #Excluindo as regiões. Não utilizado
  filter(!(uf_resd %in% c("Norte","Centro Oeste","Nordeste","Sudeste","Sul"))) |>
  #Incluindo código das UFs
  mutate(cod_ibge = recode(uf_resd, "Rondônia" = 11,"Acre" = 12, "Amazonas" = 13, "Roraima" = 14, "Pará" = 15, "Amapá" = 16,
                           "Maranhão" = 21, "Piauí" = 22, "Ceará" = 23, "Rio Grande do Norte" = 24, "Paraíba" = 25, 
                           "Pernambuco" = 26, "Alagoas" = 27, "Sergipe" = 28, "Bahia" = 29, "Minas Gerais" = 31,
                           "Espírito Santo" = 32, "Rio de Janeiro" = 33, "São Paulo" = 35, "Paraná" = 41, "Santa Catarina" = 42,
                           "Rio Grande do Sul" = 43, "Mato Grosso do Sul" = 50, "Mato Grosso" = 51, "Goiás" = 52,
                           "Distrito Federal" = 53, "Tocantins" = 17), .before=uf_resd,
         #Transofrmando em factor variáveis desejadas
         uf_resd = uf_resd |> as_factor() ) 


#Join base sinan e Pnadc
left_join(x = pop_pnadc, y = base, by = join_by("cod_ibge","uf_resd") ) -> base
rm(pop_pnadc)

#Populações PNS
#Importando percentual da populações deficiente PNS 2013 e fazendo join
#Lista dos arquivos importados
  list.files(path =  here::here("base","pcd","base","pop"), 
           pattern = "\\.xlsx$", full.names = TRUE) |>
  
  map(.x = _, ~ readxl::read_excel(path = .x, skip = 5) |> 
        
        rename(uf = "Unidade da Federação", cod_ibge = "Cód.") ) |>
  
  reduce(left_join, by = c("cod_ibge","uf") )  |>
  
  #Identificando populações com deficiência
  #São percentuais
  rename(pop_audti = ...3.x, pop_fisica = ...3.y, pop_intlec = ...3.x.x, pop_vis = ...3.y.y) |>
  
  #Remove última linha. Referência da fonte
  filter(!is.na(uf))  |> 
  mutate(cod_ibge = cod_ibge |> as.integer() ) |> 
  
  #Join na base com notificações de deficiência
  left_join(x = base, y = _, join_by("cod_ibge","uf_resd" == "uf") ) |>
  #Transforma o valor das pop PNS em percentual
  mutate(across( c(starts_with("pop") ), ~ .x/100), 
         #Coloca PNADc em milhar
         pop_pnadc = pop_pnadc/10,
         
         #Criando taxas
         tx_audt = (n_audt/(pop_pnadc*pop_audti) )*10,
         tx_fisc = (n_fisica/(pop_pnadc*pop_fisica) )*10,
         tx_intelec = (n_intelc/(pop_pnadc*pop_intlec) )*10,
         tx_visual = (n_intelc/(pop_pnadc*pop_vis) )*10 ) |> 
  
  select(cod_ibge, uf_resd, starts_with("tx") ) |> 
  #Exportando
  rio::export(x = _, "base/pcd/base/taxas_def_ufs.xlsx")



# Figura - Tipo de violência, por faixa etária ----------------------------
library(tidyverse)
library(janitor)

#Declarando pasta raiz
here::i_am("Rotinas/pcd/pcd_atlas_2026_sinan_transtorno.R")
#Importando base SINAN antiga.
load(paste0(dirname(getwd()),"/bases/sinan_violencia/sinan_14_24_transtorno.Rdata") )
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)


#Proporção do tipo de violência no clico de vida.
sinan |> 
  
  filter(def=="Sim" & grupo_viol == "Doméstica" & cs_sexo == "M" &
        !is.na(idade) & !is.na(t_viol) ) |> 
  mutate(
    cs_sexo = cs_sexo |> fct_drop(),
    grupo_viol = grupo_viol |> fct_drop(),
    #Transforma idade superior a 80 para 80.  
    idade = case_when(idade >= 80 ~ 80, .default = idade) ) |> 
  #Contagem de tipo de violência por idade
  count(idade, t_viol, name = "n", .drop = FALSE) |>
  mutate(
    #Proporção da violência na idade
    p_t_viol = round( ( n/sum(n) )*100,1), .by = c(idade) ) |> rio::export(x = _, "base/pcd/base/t_viol_idade.xlsx")
  #Gráfico
  ggplot() +
  geom_line( aes(x = idade, y = p_t_viol, color = t_viol ) ) + geom_point( aes(x = idade, y = p_t_viol, color = t_viol ) ) +
  scale_x_continuous(breaks = seq(0,80,2) ) + scale_y_continuous(breaks = seq(0,80,5), labels = scales::label_percent(scale = 1) ) +
  guides(color = guide_legend(position = "inside",nrow = 2) ) +
  theme(legend.position.inside = c(0.75, 0.93),
        axis.text.x=element_text(size=6.5),axis.text.y=element_text(size=6.5),
        axis.title.x=element_text(size=8),axis.title.y=element_text(size=8),
        plot.title = element_text(size=9),
        legend.key = element_rect(fill = "transparent", colour = NA),
        legend.background = element_rect(fill = "transparent", colour = NA) ) +
  labs(x="Idade na ocasião da ocorrência", y = "%de violência na idade.", color = "", title = "") 



ggsave(filename ="base/pcd/figuras/Idade x Tipo de Violência.bmp",width = 8,height = 5,device='bmp', dpi=150)
ggsave(filename ="base/pcd/figuras/Idade x Tipo de Violência.eps",width = 8,height = 5, dpi=150)



# # Provável autor da violência doméstica e idade --------------------------------------------------
# library(tidyverse)
# library(janitor)
# 
# here::i_am("Rotinas/SINAN_transtorno_atlas_2026.R")
# #Carrgando base SINAN Violência
# load(paste0(dirname(getwd()),"/bases/sinan_violencia/sinan_14_24_transtorno.Rdata") )
# year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)
# 
# #Vairável com o(s) provávei(s) autore(s) da agressão:
# capturar_nomes_sim <- function(x) {
#   nomes_sim <- names(x)[x == "Sim"]
#   if (length(nomes_sim) == 0) {
#     nomes_sim <- "Não/Ignorado/Missing"
#   } else {
#     nomes_sim <- paste(nomes_sim, collapse = ", ")
#   }
#   return(nomes_sim)
# }
# 
# # Adicionar nova variável que captura os nomes das violências que atendem a condição "Sim"
# sinan |> 
#   select(rel_pai,  rel_mae,  rel_pad, rel_conj, rel_excon, rel_namo, rel_exnam, rel_filho, rel_desco, 
#          rel_irmao, rel_conhec, rel_cuida, rel_patrao, rel_inst, rel_pol, rel_propri, rel_outros, rel_mad ) %>%  
#   #Aplica a função caputrar_nomes_sim as colunas de violência
#   mutate(nome_rel = apply(., 1, capturar_nomes_sim) |> as_factor() ) |> select(nome_rel) |>
#   bind_cols(sinan) -> sinan
# rm(capturar_nomes_sim)    
# gc()
# 
# 
# sinan |> 
#   
#   dplyr::filter(def=="Sim" & grupo_viol == "Doméstica" & cs_sexo == "M" & 
#                 ano_not %in% year) |> 
#  mutate(
#     cs_sexo = cs_sexo |> fct_drop(),
#     grupo_viol = grupo_viol |> fct_drop(),
#     #Removendo rel_ do início da string.
#     #Substituição de mae, por Mãe
#     nome_rel = nome_rel |> 
#       str_replace_all( c("(?i)rel_" = "", "\\bmae\\b" = "mãe",
#                          "filho" = "filho(a)", "irmao" = "irmã(ão)") ) |> 
#       #Colocar primeira letra da string maiúscula
#       stringr::str_to_sentence(),
#     
#     #Transforma contagens pouco frequentes na categoria outros   
#     nome_rel = nome_rel |> fct_lump(prop = 0.0045, other_level = "Outros"), 
#     #Transforma idade superior a 80 para 80.  
#     idade = case_when(idade >= 80 ~ 80, .default = idade) )  |>
#   
#   #Contagem de tipo de violência por idade
#   count(idade, nome_rel, name = "n", .drop = FALSE)  |> 
#   
#   mutate(
#     #Proporção da violência na idade
#     p_nome_rel = round( ( n/sum(n) )*100,1) , .by = c(idade) ) |>
#   
#   #Gráfico
#   ggplot() +
#   geom_line( aes(x = idade, y = p_nome_rel, color = nome_rel ) ) + 
#   
#   geom_point( aes(x = idade, y = p_nome_rel, color = nome_rel ) ) +
#   
#   #Apontações de algumas autoria.
#   #Mãe
#   annotate("text", x = 0, y = 47, label = "Mãe", size = 2.5, alpha = 0.6) +
#   #Namorado
#   annotate("text", x = 12.5, y = 40, label = "Namorado", size = 2.5, alpha = 0.6, fontface =2) +
#   #Pai
#   annotate("text", x = 0, y = 15, label = "Pai", size = 2.5, alpha = 0.6, fontface =2) +
#   #Padrasto
#   annotate("text", x  = 10,  y = 30, label = "Padrasto", size = 2.5, alpha = 0.6, fontface =2) +
#   #Ex-Cônjuge
#   annotate("text", x  = 33,  y = 29, label = "Ex-Cônjuge", size = 2.5, alpha = 0.6, fontface =2) +
#   #Côjuge
#   annotate("text", x  = 33,  y = 58, label = "Cônjuge", size = 2.5, alpha = 0.6, fontface =2) +
#   #Filho
#   annotate("text", x  = 65,  y = 58, label = "Filho(a)", size = 2.5, alpha = 0.6, fontface =2) +
#   
#   scale_x_continuous(breaks = seq(0,80,2) ) + scale_y_continuous(breaks = seq(0,80,5), labels = scales::label_percent(scale = 1) ) +
#   guides(color = guide_legend(position = "inside",nrow = 2) ) +
#   theme(legend.position.inside = c(0.43, 0.93), legend.text = element_text(size = 10),
#         axis.text.x=element_text(size=6.5),axis.text.y=element_text(size=6.5),
#         axis.title.x=element_text(size=8),axis.title.y=element_text(size=8),
#         legend.key = element_rect(fill = "transparent", colour = NA),
#         legend.background = element_rect(fill = "transparent", colour = NA) ) +
#   labs(x="Idade", y = "%de provável autor na idade.", color = "", title = "") 
# 
# 
# 
# 
# ggsave(filename ="provável_autor_idade.bmp",width = 9,height = 5,device='bmp', dpi=150)
# #ggsave(filename ="provável_autor_idade.eps",width = 8,height = 5, dpi=150)
# 
# 
# #Tabela idade e provável autor.
# sinan |> 
#   
#   dplyr::filter(def=="Sim" & grupo_viol == "Doméstica" & cs_sexo == "M") |> droplevels() |> 
#   
#   mutate(
#     #Removendo rel_ do início da string.
#     #Substituição de mae, por Mãe
#     nome_rel = nome_rel |> 
#       str_replace_all( c("(?i)rel_" = "", "\\bmae\\b" = "mãe",
#                          "filho" = "filho(a)", "irmao" = "irmã(ão)") ) |> 
#       #Colocar primeira letra da string maiúscula
#       stringr::str_to_sentence(),
#     
#     #Transforma contagens pouco frequentes na categoria outros   
#     nome_rel = nome_rel |> fct_lump(prop = 0.025, other_level = "Outros"), 
#     #Transforma idade superior a 80 para 80.  
#     idade = case_when(idade >= 80 ~ 80, .default = idade) )  |>
#   
#   #Contagem de tipo de violência por idade
#   count(idade,nome_rel, name = "n", .drop = FALSE)  |> 
#   
#   mutate(
#     #Proporção da violência na idade
#     p_nome_rel = round( ( n/sum(n) )*100,1) , .by = c(idade) ) |>
#   
#   pivot_wider(names_from = nome_rel, values_from = c(n,p_nome_rel) ) |>
#   
#   rio::export(x = _, "provável_autor_idade.xlsx")


    Não ficou bom.





# Tabelas PcD -------------------------------------------------
library(tidyverse)
library(janitor)

here::i_am("Rotinas/SINAN_transtorno_atlas_2026.R")
#Carrgando base SINAN Violência
load(paste0(dirname(getwd()),"/bases/sinan_violencia/sinan_14_24_transtorno.Rdata") )
year <- as.integer(format(Sys.Date(), "%Y")) - 2;gc()

#Cobertura municipal das pessoas com deficiência - Municípios e CNES com ao menos uma notificação
sinan %>% filter(!is.na(id_municip)|!is.na(id_unidade)) %>%
  group_by(ano_not) %>% summarise(Municípios = n_distinct(id_municip),
                                  CNES = n_distinct(id_unidade))

#Notificações pessoas com deficiência
sinan %>% filter(def == "Sim" & grupo_viol!="Autoprovocada") %>%
  tabyl(ano_not,cs_sexo) %>% adorn_totals(where = c("col"))

#Notificações deficiência auditiva
sinan %>% filter(def_auditi == "Sim" & grupo_viol!="Autoprovocada") %>%
  tabyl(ano_not,cs_sexo) %>% adorn_totals(where = c("col"))

#Notificações deficiência Física
sinan %>% filter(def_fisica == "Sim" & grupo_viol!="Autoprovocada") %>%
  tabyl(ano_not,cs_sexo) %>% adorn_totals(where = c("col"))


#Notificações deficiência Intelectual
sinan %>% filter(def_mental == "Sim" & grupo_viol!="Autoprovocada") %>%
  tabyl(ano_not,cs_sexo) %>% adorn_totals(where = c("col"))


#Notificações deficiência Visual
sinan %>% filter(def_visual == "Sim" & grupo_viol!="Autoprovocada") %>%
  tabyl(ano_not,cs_sexo) %>% adorn_totals(where = c("col"))

#TipodefxAgr-8.1
#tipo de deficiência por grupo agressor - GERAL
sinan %>% 
  filter(ano_not == year & def=="Sim" & grupo_viol!="Autoprovocada") %>%
  
  mutate(tipodef = fct_na_value_to_level(tipodef, level = "Missing") )  |>
  
  tabyl(tipodef,grupo_viol, show_na = T, show_missing_levels = F) %>%
  
  adorn_totals(where = "col") %>%
  
  arrange(desc(Total)) %>% #Ordem das linhas
  adorn_totals(where = "row") %>%
  adorn_percentages("row") %>%
  adorn_pct_formatting(digits = 2) %>%
  adorn_ns(position = "front",
           ns = tabyl(filter(sinan,ano_not == year & def=="Sim" & grupo_viol!="Autoprovocada"),
                      tipodef,grupo_viol,show_na = T, show_missing_levels = F) %>%
             adorn_totals(where = "col") %>%
             arrange(desc(Total)) %>%
             adorn_totals(where = "row")) %>%
  #Como Fazer isso melhor?
  relocate(Misto, .before = Institucional) %>% relocate(Doméstica, .before = Comunitária) %>%
  #adorn_title(row_name = "Tipo de deficiência", col_name = "Grupo de Contexto/Autoria") %>%
  knitr::kable(format = "pipe")


#tipo de deficiência por grupo agressor - MULHER
sinan %>% filter(ano_not == year & cs_sexo == "F" & def=="Sim" & 
                   grupo_viol!="Autoprovocada") %>%
  
  mutate(tipodef = fct_na_value_to_level(tipodef, level = "Missing") )  |>
  
  tabyl(tipodef,grupo_viol, show_na = T, show_missing_levels = F) %>%
  adorn_totals(where = "col") %>%
  arrange(desc(Total)) %>% #Ordem das linhas
  adorn_totals(where = "row") %>%
  adorn_percentages("row") %>%
  adorn_pct_formatting(digits = 2) %>%
  adorn_ns(position = "front",
           ns = tabyl(filter(sinan,ano_not == year & cs_sexo == "F" & def=="Sim" & grupo_viol!="Autoprovocada"),
                      tipodef,grupo_viol,show_na = T, show_missing_levels = F) %>%
             adorn_totals(where = "col") %>%
             arrange(desc(Total)) %>%
             adorn_totals(where = "row")) %>%
  #Como Fazer isso melhor?
  relocate(Misto, .before = Institucional) %>% relocate(Doméstica, .before = Comunitária) %>%
  #adorn_title(row_name = "Tipo de deficiência", col_name = "Grupo de Contexto/Autoria") %>%
  knitr::kable(format = "pipe",caption = "Tipo de deficiência por grupo agressor - MULHER")


#tipo de deficiência por grupo agressor - Homem
sinan %>% filter(ano_not == year & cs_sexo == "M" & def=="Sim" & 
                   grupo_viol!="Autoprovocada") %>%
  
  mutate(tipodef = fct_na_value_to_level(tipodef, level = "Missing") )  |>
  
  tabyl(tipodef,grupo_viol, show_na = T, show_missing_levels = F) %>%
  adorn_totals(where = "col") %>%
  arrange(desc(Total)) %>% #Ordem das linhas
  adorn_totals(where = "row") %>%
  adorn_percentages("row") %>%
  adorn_pct_formatting(digits = 2) %>%
  adorn_ns(position = "front",
           ns = tabyl(filter(sinan,ano_not == year & cs_sexo == "M" & def=="Sim" & grupo_viol!="Autoprovocada"),
                      tipodef,grupo_viol,show_na = T, show_missing_levels = F) %>%
             adorn_totals(where = "col") %>%
             arrange(desc(Total)) %>%
             adorn_totals(where = "row")) %>%
  #Como Fazer isso melhor?
  relocate(Misto, .before = Institucional) %>% relocate(Doméstica, .before = Comunitária) %>%
  #adorn_title(row_name = "Tipo de deficiência", col_name = "Grupo de Contexto/Autoria") %>%
  knitr::kable(format = "pipe",caption = "Tipo de deficiência por grupo agressor - Homem")



###Grupo agressor por faixa etária -  Agrxfxet80-8.3
#Criando  Faixa etária 80+
sinan %>% mutate(fxet80 = as.factor(case_when(
  nu_idade_n<=4009 ~ "0 a 9",
  nu_idade_n>=4010 & nu_idade_n<=4019 ~ "10 a 19",
  nu_idade_n>=4020 & nu_idade_n<=4029 ~ "20 a 29",
  nu_idade_n>=4030 & nu_idade_n<=4039 ~ "30 a 39",
  nu_idade_n>=4040 & nu_idade_n<=4049 ~ "40 a 49",
  nu_idade_n>=4050 & nu_idade_n<=4059 ~ "50 a 59",
  nu_idade_n>=4060 & nu_idade_n<=4069 ~ "60 a 69",
  nu_idade_n>=4070 & nu_idade_n<=4079 ~ "70 a 79",
  nu_idade_n>=4080 & !is.na(nu_idade_n) ~    "80 ou mais"))) -> sinan

#Grupo Agresso x Faixa etária 80 - GERAL
sinan %>% filter(ano_not == year & def=="Sim" & grupo_viol!="Autoprovocada") %>%
  tabyl(grupo_viol,fxet80, show_na = F, show_missing_levels = F) %>%
  adorn_totals(where = c("col","row")) %>%
  adorn_percentages("row") %>% adorn_pct_formatting(digits = 2) %>%  adorn_ns(position = "front") |>
  rio::export(x= _ ,"agressor.xlsx" )
  #knitr::kable(format = "pipe",caption = "Grupo agressor x Faixa etária 80 - GERAL")

#Grupo Agresso x Faixa etária 80 - Mulher
sinan %>% filter(ano_not == year & cs_sexo == "F" & def=="Sim" & grupo_viol!="Autoprovocada") %>%
  tabyl(grupo_viol,fxet80, show_na = F, show_missing_levels = F) %>%
  adorn_totals(where = c("col","row")) %>%
  adorn_percentages("row") %>% adorn_pct_formatting(digits = 2) %>%  adorn_ns(position = "front") %>%
  knitr::kable(format = "pipe",caption = "Grupo agressor x Faixa etária 80 - Mulher")

#Grupo Agresso x Faixa etária 80 - Homem
sinan %>% filter(ano_not == year & cs_sexo == "M" & def=="Sim" & grupo_viol!="Autoprovocada") %>%
  tabyl(grupo_viol,fxet80, show_na = F, show_missing_levels = F) %>%
  adorn_totals(where = c("col","row")) %>%
  adorn_percentages("row") %>% adorn_pct_formatting(digits = 2) %>%  adorn_ns(position = "front") %>%
  kable(format = "pipe",caption = "Grupo agressor x Faixa etária 80 - Homem")


###Tipo de deficiência por tipo de violência não individualizada - tipodef_t_violência-8.4
sinan %>% #filter(!is.na(tipodef)) %>%
  mutate(
    v_fisica = case_when(viol_fisic =="Sim" ~ 1, TRUE ~ 0),
    v_psico = case_when(viol_psico=="Sim" | viol_finan=="Sim" ~ 1, TRUE ~ 0),
    v_sexual = case_when(viol_sexu=="Sim" ~ 1, TRUE ~ 0),
    v_outro = case_when(viol_outr=="Sim" | viol_legal=="Sim" | viol_infan=="Sim" |
                          viol_traf=="Sim" | viol_tort=="Sim" ~ 1, TRUE ~ 0),
    v_neglig = case_when(viol_negli=="Sim" ~ 1, TRUE ~ 0 )) %>%
  filter(ano_not == year & def=="Sim" & grupo_viol!="Autoprovocada") %>%
  group_by(tipodef) %>%
  summarise(V_Física = sum(v_fisica),
            V_Psicol = sum(v_psico),
            Neglig_aband = sum(v_neglig),
            Outros = sum(v_outro),
            V_sexual = sum(v_sexual),
            notificações = n()) %>%
  arrange(desc(notificações)) %>%  #Ordem tabelas do atlas.
  adorn_totals(where = "row") #%>% rio::export(x=.,"base/pcd/base/Tipo de deficiência_Tipo de violência não individualizada_Geral.xlsx")
  kable(caption = "Tipo de deficiência x Tipo de violência não individualizada - Geral")

#tipodef_t_violência-8.4 - Mulher
sinan %>% filter(#!is.na(tipodef) & 
                   cs_sexo == "F") %>%
  mutate(
    v_fisica = case_when(viol_fisic =="Sim" ~ 1, TRUE ~ 0),
    v_psico = case_when(viol_psico=="Sim" | viol_finan=="Sim" ~ 1, TRUE ~ 0),
    v_sexual = case_when(viol_sexu=="Sim" ~ 1, TRUE ~ 0),
    v_outro = case_when(viol_outr=="Sim" | viol_legal=="Sim" | viol_infan=="Sim" |
                          viol_traf=="Sim" | viol_tort=="Sim" ~ 1, TRUE ~ 0),
    v_neglig = case_when(viol_negli=="Sim" ~ 1, TRUE ~ 0 )) %>%
  filter(ano_not == year & def=="Sim" & grupo_viol!="Autoprovocada") %>%
  group_by(tipodef) %>%
  summarise(V_Física = sum(v_fisica),
            V_Psicol = sum(v_psico),
            Neglig_aband = sum(v_neglig),
            Outros = sum(v_outro),
            V_sexual = sum(v_sexual),
            notificações = n()) %>%
  arrange(desc(notificações)) %>% #Ordem tabelas do atlas.
  adorn_totals(where = "row") #%>% rio::export(x=.,"base/pcd/base/Tipo de deficiência_Tipo de violência não individualizada_mulher.xlsx")
  kable(caption = "Tipo de deficiência x Tipo de violência não individualizada - Mulher")


#tipodef_t_violência-8.4 - Homem
sinan %>% filter(#!is.na(tipodef) & 
                   cs_sexo == "M") %>%
  mutate(
    v_fisica = case_when(viol_fisic =="Sim" ~ 1, TRUE ~ 0),
    v_psico = case_when(viol_psico=="Sim" | viol_finan=="Sim" ~ 1, TRUE ~ 0),
    v_sexual = case_when(viol_sexu=="Sim" ~ 1, TRUE ~ 0),
    v_outro = case_when(viol_outr=="Sim" | viol_legal=="Sim" | viol_infan=="Sim" |
                          viol_traf=="Sim" | viol_tort=="Sim" ~ 1, TRUE ~ 0),
    v_neglig = case_when(viol_negli=="Sim" ~ 1, TRUE ~ 0 )) %>%
  filter(ano_not == year & def=="Sim" & grupo_viol!="Autoprovocada") %>%
  group_by(tipodef) %>%
  summarise(V_Física = sum(v_fisica),
            V_Psicol = sum(v_psico),
            Neglig_aband = sum(v_neglig),
            Outros = sum(v_outro),
            V_sexual = sum(v_sexual),
            notificações = n()) %>%
  arrange(desc(notificações)) %>% #Ordem tabelas do atlas.
  adorn_totals(where = "row") #%>% rio::export(x=.,"base/pcd/base/Tipo de deficiência_Tipo de violência não individualizada_homem.xlsx")
  kable(caption = "Tipo de deficiência x Tipo de violência não individualizada - Homem")


###Tipo de violência x faixa etária 80 - t_violência x fxet80 - 8.5 - Geral
library(scales)
sinan %>% filter(!is.na(fxet80)) %>%
  mutate(
    v_fisica = case_when(viol_fisic =="Sim" ~ 1, TRUE ~ 0),
    v_psico = case_when(viol_psico=="Sim" | viol_finan=="Sim" ~ 1, TRUE ~ 0),
    v_sexual = case_when(viol_sexu=="Sim" ~ 1, TRUE ~ 0),
    v_outro = case_when(viol_outr=="Sim" | viol_legal=="Sim" | viol_infan=="Sim" |
                          viol_traf=="Sim" | viol_tort=="Sim" ~ 1, TRUE ~ 0),
    v_neglig = case_when(viol_negli=="Sim" ~ 1, TRUE ~ 0 )) %>%
  filter(ano_not == year & def=="Sim" & grupo_viol!="Autoprovocada") %>%
  group_by(fxet80) %>%
  summarise(V_Física = sum(v_fisica),
            V_Psicol = sum(v_psico),
            Neglig_aband = sum(v_neglig),
            Outros = sum(v_outro),
            V_sexual = sum(v_sexual),
            Casos = n()) %>% adorn_totals(where = "row") %>% ungroup() %>%
  # mutate(r_v_fis = round(V_Física/Casos*100,2), #Porcentagens
  #        r_v_Psi = round(V_Psicol/Casos*100,2)) %>%
  pivot_longer(cols = !c("fxet80"),names_to = "variables",values_to = "Violências") %>%
  pivot_wider(names_from = fxet80,values_from = Violências) %>%
  rio::export(x=., "base/pcd/base/t_violxfxet80.xlsx")
  kable(caption = "Tipo de Violência x Faixa etária 80 - Geral")



#Tipo de violência x faixa etária 80 - t_violência x fxet80 - 8.5 - Mulher
sinan %>% filter(!is.na(fxet80) & cs_sexo == "F") %>%
  mutate(
    v_fisica = case_when(viol_fisic =="Sim" ~ 1, TRUE ~ 0),
    v_psico = case_when(viol_psico=="Sim" | viol_finan=="Sim" ~ 1, TRUE ~ 0),
    v_sexual = case_when(viol_sexu=="Sim" ~ 1, TRUE ~ 0),
    v_outro = case_when(viol_outr=="Sim" | viol_legal=="Sim" | viol_infan=="Sim" |
                          viol_traf=="Sim" | viol_tort=="Sim" ~ 1, TRUE ~ 0),
    v_neglig = case_when(viol_negli=="Sim" ~ 1, TRUE ~ 0 )) %>%
  filter(ano_not == year & def=="Sim" & grupo_viol!="Autoprovocada") %>%
  group_by(fxet80) %>%
  summarise(V_Física = sum(v_fisica),
            V_Psicol = sum(v_psico),
            Neglig_aband = sum(v_neglig),
            Outros = sum(v_outro),
            V_sexual = sum(v_sexual),
            Casos = n()) %>% adorn_totals(where = "row") %>% ungroup() %>%
  # mutate(r_v_fis = round(V_Física/Casos*100,2), #Porcentagens
  #        r_v_Psi = round(V_Psicol/Casos*100,2)) %>%
  pivot_longer(cols = !c("fxet80"),names_to = "variables",values_to = "Violências") %>%
  pivot_wider(names_from = fxet80,values_from = Violências) %>%
  rio::export(x=., "base/pcd/base/t_violxfxet80_mulher.xlsx")
  kable(caption = "Tipo de Violência x Faixa etária 80 - Mulher")



#Tipo de violência x faixa etária 80 - t_violência x fxet80 - 8.5 - Homem
sinan %>% filter(!is.na(fxet80) & cs_sexo == "M") %>%
  mutate(
    v_fisica = case_when(viol_fisic =="Sim" ~ 1, TRUE ~ 0),
    v_psico = case_when(viol_psico=="Sim" | viol_finan=="Sim" ~ 1, TRUE ~ 0),
    v_sexual = case_when(viol_sexu=="Sim" ~ 1, TRUE ~ 0),
    v_outro = case_when(viol_outr=="Sim" | viol_legal=="Sim" | viol_infan=="Sim" |
                          viol_traf=="Sim" | viol_tort=="Sim" ~ 1, TRUE ~ 0),
    v_neglig = case_when(viol_negli=="Sim" ~ 1, TRUE ~ 0 )) %>%
  filter(ano_not == year & def=="Sim" & grupo_viol!="Autoprovocada") %>%
  group_by(fxet80) %>%
  summarise(V_Física = sum(v_fisica),
            V_Psicol = sum(v_psico),
            Neglig_aband = sum(v_neglig),
            Outros = sum(v_outro),
            V_sexual = sum(v_sexual),
            Casos = n()) %>% adorn_totals(where = "row") %>% ungroup() %>%
  # mutate(r_v_fis = round(V_Física/Casos*100,2), #Porcentagens
  #        r_v_Psi = round(V_Psicol/Casos*100,2)) %>%
  pivot_longer(cols = !c("fxet80"),names_to = "variables",values_to = "Violências") %>%
  pivot_wider(names_from = fxet80,values_from = Violências) %>%
  rio::export(x=., "base/pcd/base/t_violxfxet80_homem.xlsx")
  kable(caption = "Tipo de Violência x Faixa etária 80 - Homem")
