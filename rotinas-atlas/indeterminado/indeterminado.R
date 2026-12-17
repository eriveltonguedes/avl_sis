
# Usando Microdados SIM -----------------------------------------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Indeterminado/indeterminado.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_96_24.Rdata"))


sim_doext |>
  
  filter(intencao_homic != "Outros") |> 
  
  summarise(n_int = n(), .by = c(ano,intencao_homic) ) |>
  
  mutate(
    #Total de externas
    n_ext = sum(n_int),
    #Proporção de intenção na externa     
    p_int = round ( (n_int/n_ext)*100, 1 ),
    
    ano = make_date(ano,1), .by = ano) -> base

base |>
  
  #Gráfico
  ggplot() +
  
  geom_line(aes(x = ano, y = p_int, color = intencao_homic) ) +
  
  geom_point(aes(x = ano, y = p_int, color = intencao_homic) ) +
  
  ggrepel::geom_text_repel(aes(x = ano, y = p_int, label = p_int, color = intencao_homic), 
                           size = 3, force = 15, direction = "both",
                           show.legend = FALSE) +
  
  scale_x_date(
    NULL,
    breaks = scales::breaks_width("1 years"),
    labels = scales::label_date("'%y") ) +  
  
  guides(color = guide_legend(position = "inside", title = NULL, nrow = 1) ) +
  
  labs(y = "% do tipo de óbito em morte por causa externa") +
  
  theme(
    axis.title.y = element_text(size = 8, face = "bold"),
    axis.text = element_text(size = 8, face = "bold"),
    legend.text = element_text(face = "bold"),
    legend.position.inside = c(0.3,0.5),
    legend.key = element_blank(),
    legend.background = element_blank(),
    panel.grid.minor = element_blank() )

ggsave(filename ="base/indeterminado/figuras/obitos_externa.bmp",width = 10,
       height = 7,device='bmp', dpi=250)

ggsave(filename ="base/indeterminado/figuras/obitos_externa.eps", width = 10, 
       height = 17, device=cairo_ps, dpi=250)



# Comparação entre tabnet e estados ---------------------------------------
#Realizando comparação entre tabnet e informações estaduais
library(tidyverse)
library(janitor)
base <- readxl::read_excel("base/indeterminado/base/tabela-geral.xlsx") |>
  clean_names() |>
  
  mutate(ano = make_date(ano,1),
         fonte = replace_values(fonte,
                                "estimado" ~ "Homicídio Estimado",
                                "tabnet_estadual" ~ "Secretaria Estadual de Saúde",
                                "tabnet_MS" ~ "Ministério da Saúde  (DATASUS)") ) 



#Mortes violentas por causa indeterminada
base |>
  
  filter(obito == "mvci" ) |>
  #Gráfico
  ggplot() +
  
  geom_line(aes(x = ano, y = n_obito, color = fonte) ) +
  
  geom_point(aes(x = ano, y = n_obito, color = fonte) ) +
  
  ggrepel::geom_text_repel(aes(x = ano, y = n_obito, 
                color = fonte,
                label = format(n_obito, big.mark = ".", decimal.mark = ",") ),
                show.legend = FALSE, fontface = "bold",
                max.time = 1000, force = 10) +
  
  
  facet_wrap(vars(uf_resd), scales = "free_y", nrow = 3) +
  
  scale_x_date(
    NULL,
    breaks = scales::breaks_width("1 years"),
    labels = scales::label_date("'%y") ) +  
  
  guides(color = guide_legend(title = NULL, position = "inside") ) +
  
  labs(y = "# de MVCI") +
  
  theme(
    strip.text = element_text(face = "bold"),
    axis.title.y = element_text(size = 8, face = "bold"),
    axis.text = element_text(size = 8, face = "bold"),
    legend.text = element_text(face = "bold"),
    legend.position.inside = c(0.15,0.9),
    legend.key = element_blank(),
    legend.background = element_blank() )

ggsave(filename ="base/indeterminado/figuras/ses_datasus_mvci.bmp",width = 10,
       height = 7,device='bmp', dpi=250)

ggsave(filename ="base/indeterminado/figuras/ses_datasus_mvci.eps", width = 10, 
       height = 17, device=cairo_ps, dpi=250)


#Homicídios
base |>
  
  filter(obito != "mvci" ) |>
  #Gráfico
  ggplot() +
  
  geom_line(aes(x = ano, y = n_obito, color = fonte) ) +
  
  geom_point(aes(x = ano, y = n_obito, color = fonte) ) +
  
  ggrepel::geom_text_repel(aes(x = ano, y = n_obito, 
                               color = fonte,
                               label = format(n_obito, big.mark = ".", decimal.mark = ",") ),
                           show.legend = FALSE, fontface = "bold",
                           max.time = 1000, force = 10) +
  
  
  facet_wrap(vars(uf_resd), scales = "free_y", nrow = 3) +
  
  scale_x_date(
    NULL,
    breaks = scales::breaks_width("1 years"),
    labels = scales::label_date("'%y") ) +  
  
  guides(color = guide_legend(title = NULL, position = "inside") ) +
  
  labs(y = "# de Homicídios") +
  
  theme(
    strip.text = element_text(face = "bold"),
    axis.title.y = element_text(size = 8, face = "bold"),
    axis.text = element_text(size = 8, face = "bold"),
    legend.text = element_text(face = "bold"),
    legend.position.inside = c(0.15,0.83),
    legend.key = element_blank(),
    legend.background = element_blank() )

ggsave(filename ="base/indeterminado/figuras/ses_datasus_homic.bmp",width = 10,
       height = 7,device='bmp', dpi=250)

ggsave(filename ="base/indeterminado/figuras/ses_datasus_homic.eps", width = 10, 
       height = 17, device=cairo_ps, dpi=250)


#EXportando a tabela
base <- readxl::read_excel("base/indeterminado/base/tabela-geral.xlsx") |>
  clean_names()

base |>
  pivot_wider(id_cols = c(ano), 
              names_from = c(obito,fonte,uf_resd),
              values_from = n_obito) |> 
  #Exportando a tabela
  rio::export(x = _, "base/indeterminado/base/comparacao.xlsx")
