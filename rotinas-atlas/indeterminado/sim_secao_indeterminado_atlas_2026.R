library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Indeterminado/sim_secao_indeterminado_atlas_2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_14_24.Rdata"))
#últimos dez anos
year <- seq(as.integer(format(Sys.Date(), "%Y")) - 12, as.integer(format(Sys.Date(), "%Y")) - 2)

#Contagem de mvci, por ano e UF
sim_doext |> 
  #Filtro das intenções de interesse.
  filter(intencao_homic  == "Indeterminado") |>
  #Poderia adcionar total brasil. Mas precisa adicionar brasil na pop. Vou acrescentar brasil ao juntas as bases.
  count(ano,cod_uf_resd,def_uf_resd, name = "Indeterminado") |>
  #Atlas 2026, elaborado através de duckdb. Números como caracter
  mutate(cod_uf_resd = cod_uf_resd |> as.integer() ) -> indt

##Importando população.
#Caminho do excel com pnadc
excel_pnadc <- paste0(dirname(getwd()),"/bases/populacao/PNADc/Pop_Geral_UFs_PNADc.xlsx") 

#Importação e empilhando os últimos dez anos da PNADc
pop_pnadc <- map_dfr(
  #Tail informa que desejamos os últimos dez anos da pnadc
  .x = tail(readxl::excel_sheets(excel_pnadc), 11),
  
  ~ readxl::read_excel(path = excel_pnadc, sheet = .x) ) |>
  
  #Selecionando população geral
  select(UF,ano,Pop)
rm(excel_pnadc)

#Tratamento base com população PNADc
pop_pnadc |> rename(uf = UF) |>
  #Excluindo as regiões. Não utilizado
  filter(!(uf %in% c("Norte","Centro Oeste","Nordeste","Sudeste","Sul"))) |>
  #Incluindo código das UFs
  mutate(cod_ibge = recode(uf, "Rondônia" = 11,"Acre" = 12, "Amazonas" = 13, "Roraima" = 14, "Pará" = 15, "Amapá" = 16,
                           "Maranhão" = 21, "Piauí" = 22, "Ceará" = 23, "Rio Grande do Norte" = 24, "Paraíba" = 25, 
                           "Pernambuco" = 26, "Alagoas" = 27, "Sergipe" = 28, "Bahia" = 29, "Minas Gerais" = 31,
                           "Espírito Santo" = 32, "Rio de Janeiro" = 33, "São Paulo" = 35, "Paraná" = 41, "Santa Catarina" = 42,
                           "Rio Grande do Sul" = 43, "Mato Grosso do Sul" = 50, "Mato Grosso" = 51, "Goiás" = 52,
                           "Distrito Federal" = 53, "Tocantins" = 17), .before=uf,
         #Transofrmando em factor variáveis desejadas
         ano = ano |> as_factor(),
         uf = uf |> as_factor() ) -> pop_pnadc

#Join homicídios e população.  
left_join(x = indt, y = pop_pnadc, by = join_by("ano","cod_uf_resd" == "cod_ibge","def_uf_resd" == "uf") ) |>
  #O código da UF não é mais necessário
  select(!c(cod_uf_resd) ) -> base
rm(indt,pop_pnadc)

#Acrescentando total Brasil e criando taxas
base %>%
  bind_rows(. |>
              summarise(def_uf_resd="Brasil" |> as.factor(),
                        Pop = sum(Pop),
                        Indeterminado = sum(Indeterminado), .by=ano) ) |>
  #Taxa de mvci Padrão Atlas. A taxa somente com uma casa decimal.
  mutate(tx_mvci = format(round((Indeterminado/Pop)*100000,digits = 1) ) |> as.double() ) -> base


#Tabela formato wide do número de mvci
base |> select(ano,def_uf_resd,Indeterminado) |>
  pivot_wider(names_from = ano, values_from = Indeterminado) %>%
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
  
  #Ordenando a linha de população seguindo a ordem do atlas.
  slice(match(c("Brasil", "Acre", "Alagoas", "Amapá", "Amazonas", "Bahia","Ceará","Distrito Federal","Espírito Santo","Goiás",
                "Maranhão","Mato Grosso","Mato Grosso do Sul","Minas Gerais","Pará","Paraíba","Paraná","Pernambuco","Piauí",
                "Rio de Janeiro","Rio Grande do Norte","Rio Grande do Sul","Rondônia","Roraima","Santa Catarina","São Paulo",
                "Sergipe","Tocantins"), def_uf_resd) ) |>
  # Converte as colunas numéricas para caracteres e substitui pontos por vírgulas.
  #Assim fica mais fácil converter para numérico no excel.
  mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ","))) %>%
  #Necessário para colocar o título
  #as_tibble() |>
  #Nota de rodapé
  add_row(
    def_uf_resd = "MS/SVS/CGIAE - Sistema de Informações sobre Mortalidade (SIM). Elaboração: Diest/Ipea e FBSP. Nota: O número de óbitos de intenção indeterminada foi obtido pela soma das seguintes CIDs 10: Y10-Y34, ou seja, óbitos causados por eventos cuja intenção é indeterminada.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Número de Mortes Violentas por Causa Indeterminada, por UF {min(year)}–{max(year)}") ) |>
  #Exportando tabela.
  rio::export(x= _ ,"base/indeterminado/base/n_mvci_uf_br.xlsx")


#Tabela formato wide da taxa de mvci
base |> select(ano,def_uf_resd,tx_mvci) |>
  pivot_wider(names_from = ano, values_from = tx_mvci) %>%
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
  
  #Ordenando a linha de população seguindo a ordem do atlas.
  slice(match(c("Brasil", "Acre", "Alagoas", "Amapá", "Amazonas", "Bahia","Ceará","Distrito Federal","Espírito Santo","Goiás",
                "Maranhão","Mato Grosso","Mato Grosso do Sul","Minas Gerais","Pará","Paraíba","Paraná","Pernambuco","Piauí",
                "Rio de Janeiro","Rio Grande do Norte","Rio Grande do Sul","Rondônia","Roraima","Santa Catarina","São Paulo",
                "Sergipe","Tocantins"), def_uf_resd) ) |>
  # Converte as colunas numéricas para caracteres e substitui pontos por vírgulas.
  #Assim fica mais fácil converter para numérico no excel.
  mutate(across(where(is.numeric), ~ str_replace_all(as.character(.), "\\.", ","))) %>%
  #Necessário para colocar o título
  #as_tibble() |>
  #Nota de rodapé
  add_row(
    def_uf_resd = "Fonte: IBGE - Pesquisa Nacional por Amostra de Domicílios Contínua (PNADc) e MS/SVS/CGIAE - Sistema de Informações sobre Mortalidade (SIM). Elaboração: Diest/Ipea e FBSP. Nota: O número de óbitos de intenção indeterminada foi obtido pela soma das seguintes CIDs 10: Y10-Y34, ou seja, óbitos causados por eventos cuja intenção é indeterminada.") |>
  #Título da Tabela
  adorn_title(placement = "top", row_name = "",
              col_name = glue::glue("Taxa de MVCI, por UF {min(year)}–{max(year)}") ) |> 
  #Exportando tabela.
  rio::export(x= _ ,"base/indeterminado/base/tx_mvci_uf_br.xlsx")




# Série Histórica Cid 9 e CID 10 ------------------------------------------
library(tidyverse)
library(janitor)
#Pasta raiz
here::i_am("Rotinas/Indeterminado/sim_secao_indeterminado_atlas_2026.R") 
#Importação base de interesse
load(paste0(dirname(getwd()),"/bases/sim/RData/simcid9.RData") )


base |>
  filter(
    str_detect(causabas,
    #Indeterminadas           
    paste("^980",
          "^981",
          "^982",
          "^983",
          "^984",
          "^985",
          "^986",
          "^987",
          "^988",
          "^989",
          sep = "|") ) ) |> count(ano, name = "n_int") |> 
  
 left_join(x = _, y =

#Mortes externas
base |>
  filter(
    between(
      as.numeric(str_sub(as.character(causabas), 1, 3)), 800, 999 ) ) |> 
  count(ano, name = "n_ext") , by = c("ano") ) -> cid9
    

#Importação base cid 10
load(paste0(dirname(getwd()),"/bases/sim/RData/sim_doext_96_24.Rdata"))


sim_doext |>
  summarise(
  n_ext = n(),  
  n_int = sum(intencao_homic == "Indeterminado"), .by = ano ) |>
  
  bind_rows(cid9) |> arrange(ano) |>
  mutate(p_int = round( (n_int/n_ext)*100,1) ) -> base

rm(list = setdiff(ls(),"base") )


base |>
  mutate(ano = make_date(ano,1) ) |>
  #Gráfico
  ggplot() +
  
  geom_line(aes(x = ano, y = p_int) ) + geom_point(aes(x = ano, y = p_int) ) +
  
  ggrepel::geom_text_repel(aes(x = ano, y = p_int, 
          label = format(p_int, big.mark = ".", decimal.mark = ",") ),
          size = 3, force = 20, max.time = 10, nudge_y = 0.01, nudge_x = -0.05) +
  
  scale_y_continuous(breaks = seq(5,21,1),
                     labels = scales::label_percent(scale = 1) ) +
  
  scale_x_date(NULL,
               breaks = scales::breaks_width("1 years"),
               labels = scales::label_date("'%y"),
               expand = c(0.01,0) )    +
  
  labs(y = "") +
  
  theme(
        axis.text = element_text(size = 8 ,face = "bold"),
        panel.grid.minor = element_blank(),
        plot.margin = margin(5, 5, 0, 5),
        panel.spacing = unit(0.5, "lines") )


ggsave(filename ="base/indeterminado/figuras/cid9_cid10.bmp",width = 10,
       height = 7,device='bmp', dpi=250)

ggsave(filename ="base/indeterminado/figuras/cid9_cid10.eps", width = 10, 
       height = 17, device=cairo_ps, dpi=250)
