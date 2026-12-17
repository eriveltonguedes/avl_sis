


# Evolução dos tipo de violência contra mulher indígena ------------------------------------------
library(tidyverse)
library(janitor)

here::i_am("Rotinas/Indigena/sinan_base_atiga_indigena_atlas_2026.R")
#Carrgando base SINAN Violência
load(paste0(dirname(getwd()),"/bases/sinan_violencia/sinan_14_24_transtorno.Rdata") )
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2);gc()


#Gráfico com quadros das quatro violências
sinan |>
  
  mutate(
    t_viol = fct_recode(t_viol,"V. Psicológica" = "V.Psico") ) |>
  
  filter(
         cs_raca == "Indígena" & 
           
        cs_sexo == "F" &   
    
         t_viol %in% c("Negligência","V.Física","V. Psicológica","V.Sexual") &
          
         grupo_viol!="Autoprovocada" & ano_not %in% year ) |> droplevels() |>
  
  #contagem de notificações
  count(ano_not, t_viol) |> #rio::export(x = _, "n_viol_domest_indi.xlsx")
  
  ggplot() +
  
  geom_line( aes(x = ano_not, y = n, color = t_viol, group = t_viol) ) + 
  
  geom_point( aes(x = ano_not, y = n, color = t_viol) ) +
  
  ggrepel::geom_text_repel(aes(x= ano_not, y = n, color = t_viol,
                           label = scales::comma(n, big.mark = ".", decimal.mark = ",") ), 
                           size = 6.5, show.legend = FALSE ) +
  
  scale_y_continuous(breaks = seq(0,1400,200) ) +
  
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

ggsave(filename = "base/indio/base/figura/V. não letal_eca.bmp", width = 15,height = 10,dpi=250)
ggsave(filename = "base/indio/base/figura/V. não letal_eca.eps", width = 15,height = 10,dpi=350)
