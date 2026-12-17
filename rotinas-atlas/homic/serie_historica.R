library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Idoso/quedas.R")
#Importação base cid10
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_96_24.Rdata"))
#Importação base cid9
load(paste0(dirname(getwd()),"/bases/sim/RData/simcid9.RData"))

#Base de homicídios ci9 + cid10
bind_rows(
#Base cid9. Óbitos por homicídio
cid9 |> 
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
                     sep = "|") ) )  |>
  summarise(n = n(), .by = ano),


#Gráfico Homicídio
sim_doext |>
  filter(intencao_homic == "Homicídio") |>
  summarise(n = n(), .by = ano) |>
  arrange(ano)  ) -> base



#Gráfico
   base |> 
     mutate(
       
     ano = make_date(ano,1) ) |>
     
     
     ggplot() +
     
     geom_line(aes(x = ano, y = n) ) + 
     
     geom_point(aes(x = ano, y = n) ) +
     
     ggrepel::geom_text_repel(aes(x = ano, y = n, label = format( n, big.mark = ".", decimal.mark = ",") ), 
                              size = 3, force = 20, max.time = 10, nudge_y = 1000,
                              show.legend = FALSE, seed = 787) +
     
     scale_x_date(
       NULL,
       breaks = scales::breaks_width("1 years"),
       
       labels = scales::label_date("'%y") ) +  
     
     scale_y_continuous(name = "Nº de homicídios",
                        breaks = scales::breaks_extended(8),
                        labels = scales::label_number(scale_cut = scales::cut_short_scale() ) ) +
     
     theme( 
       axis.text.x = element_text(size = 7, face = "bold"),
       plot.margin = margin(5, 5, 0, 5),
       panel.spacing = unit(0.5, "lines"),
       panel.grid.minor = element_blank() )
   
   
ggsave(filename = "base/homic/figuras/trajetoria7924_homic.bmp", width = 9, height = 6.5, dpi=250)
   
   