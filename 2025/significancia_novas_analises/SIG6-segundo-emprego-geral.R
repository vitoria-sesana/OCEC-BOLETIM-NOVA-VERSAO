# TOTAL GERAL COM SEGUNDO TRABALHO 

total_ST <- 
  svytotal(
    ~ com_outros_trabalhos,
    design = base_design_anual,
    na.rm = TRUE
  )

ic_total_ST<-
  confint(
    object = total_ST, 
    level = nivel_confianca
  )

total_ST
ic_total_ST

total_ST<- as.data.frame(total_ST)

tab_total_ST<- 
  cbind(
    total_ST,
    ic_total_ST
  ) %>% 
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "com_outros_trabalhos")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Total" = "total",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  arrange(desc(`Total`)) %>% 
  mutate(across(where(is.numeric), round)) %>% 
  mutate(across(where(is.numeric), ~ round(.x, decimais_prop)))


tab_total_ST
tab_total_ST_criativo


# 1) Segundo trabalho criativo -----------------------------------------------

## total ----

total_ST_criativo <- 
  svytotal(
    ~ ocupacao_criativo_segundo_trabalho,
    design = base_design_anual,
    na.rm = TRUE
  )

ic_total_ST_criativo <-
  confint(
    object = total_ST_criativo, 
    level = nivel_confianca
  )

total_ST_criativo
ic_total_ST_criativo

total_ST_criativo <- as.data.frame(total_ST_criativo)

tab_total_ST_criativo <- 
  cbind(
    total_ST_criativo,
    ic_total_ST_criativo
  ) %>% 
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "ocupacao_criativo_segundo_trabalho")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Total" = "total",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  arrange(desc(`Total`)) %>% 
  mutate(across(where(is.numeric), round)) %>% 
  mutate(across(where(is.numeric), ~ round(.x, decimais_prop)))


tab_total_ST_criativo

## proporção ----

prop_ST_criativo <- 
  svymean(
    ~ ocupacao_criativo_segundo_trabalho,
    design = base_design_anual,
    na.rm = TRUE
  )

ic_prop_ST_criativo <-
  confint(
    object = prop_ST_criativo, 
    level = nivel_confianca
  )

prop_ST_criativo
ic_prop_ST_criativo

prop_ST_criativo <- as.data.frame(prop_ST_criativo)

tab_prop_ST_criativo <- 
  cbind(
    prop_ST_criativo,
    ic_prop_ST_criativo
  ) %>% 
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "ocupacao_criativo_segundo_trabalho")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Proporção" = "mean",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  )  %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

tab_prop_ST_criativo



# 3) Segmentos --------------

## total ----

total_ocupados_segmentos_ST_ES <- 
  svytotal(
    ~Segmento_Criativo_Agrupado_segundo_trabalho,
    design = subset(
      base_design_anual, 
      ocupacao_criativo_segundo_trabalho == "Segundo Trab Criativo" 
    ),
    na.rm = TRUE
  ) 

ic_total_ocupados_segmentos_ST_ES<-
  confint(
    object = total_ocupados_segmentos_ST_ES, 
    level = nivel_confianca
  )

total_ocupados_segmentos_ST_ES
ic_total_ocupados_segmentos_ST_ES

total_ocupados_segmentos_ST_ES <- as.data.frame(total_ocupados_segmentos_ST_ES)

tab_total_segmento_ST_ES <- 
  cbind(
    total_ocupados_segmentos_ST_ES,
    ic_total_ocupados_segmentos_ST_ES
  ) %>%  
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "Segmento_Criativo_Agrupado_segundo_trabalho")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Total" = "total",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  arrange(desc(`Total`)) %>% 
  mutate(across(where(is.numeric), round)) %>% 
  mutate(across(where(is.numeric), ~ round(.x, decimais_total)))


tab_total_segmento_ST_ES

## proporção ----

prop_ocupados_segmentos_ST_ES <- 
  svymean(
    ~Segmento_Criativo_Agrupado_segundo_trabalho,
    design = subset(
      base_design_anual, 
      ocupacao_criativo_segundo_trabalho == "Segundo Trab Criativo" 
    ),
    na.rm = TRUE
  )

ic_prop_ocupados_segmentos_ST_ES<-
  confint(
    object = prop_ocupados_segmentos_ST_ES, 
    level = nivel_confianca
  )

prop_ocupados_segmentos_ST_ES
ic_prop_ocupados_segmentos_ST_ES

prop_ocupados_segmentos_ST_ES <- as.data.frame(prop_ocupados_segmentos_ST_ES)

tab_prop_segmento_ST_ES <- 
  cbind(
    prop_ocupados_segmentos_ST_ES,
    ic_prop_ocupados_segmentos_ST_ES
  ) %>%  
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "Segmento_Criativo_Agrupado_segundo_trabalho")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Proporção" = "mean",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))


tab_prop_segmento_ST_ES

# cultura e segundo emprego -----------------------------------------------



# 5) sexo ----------------------------------------------------------------

## total ----

total_ST_femi <- 
  svytotal(
    ~V2007,
    design = subset(
      base_design_anual, 
      ocupacao_criativo_segundo_trabalho == "Segundo Trab Criativo" 
    ),
    na.rm = TRUE
  ) 

ic_total_ST_femi <-
  confint(
    object = total_ST_femi, 
    level = nivel_confianca
  )

total_ST_femi
ic_total_ST_femi

total_ST_femi <- as.data.frame(total_ST_femi)

tab_total_ST_femi <- 
  cbind(
    total_ST_femi,
    ic_total_ST_femi
  ) %>%  
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "V2007")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Total" = "total",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  arrange(desc(`Total`)) %>% 
  mutate(across(where(is.numeric), round)) %>% 
  mutate(across(where(is.numeric), ~ round(.x, decimais_total)))


tab_total_ST_femi

## proporção ----

prop_ST_femi <- 
  svymean(
    ~V2007,
    design = subset(
      base_design_anual, 
      ocupacao_criativo_segundo_trabalho == "Segundo Trab Criativo" 
    ),
    na.rm = TRUE
  )

ic_prop_ST_femi<-
  confint(
    object = prop_ST_femi, 
    level = nivel_confianca
  )

prop_ST_femi
ic_prop_ST_femi

prop_ST_femi <- as.data.frame(prop_ST_femi)

tab_prop_ST_femi <- 
  cbind(
    prop_ST_femi,
    ic_prop_ST_femi
  ) %>%  
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "V2007")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Proporção" = "mean",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))


tab_prop_ST_femi

## teste -----
# prop_sexo_ES_teste <-
#     svymean(
#       ~factor(V2007),
#       design = subset(
#         base_design_anual,
#         ocupacao_criativo_segundo_trabalho == "Segundo Trab Criativo" 
#       ),
#       na.rm = TRUE
#     )
#   prop_sexo_ES_teste
# 
#   contraste <- svycontrast(
#     prop_sexo_ES_teste,
#     quote(`factor(V2007)Feminino` - `factor(V2007)Masculino`)
#   )
# 
#   coef(contraste)
#   SE(contraste)
#   t <- coef(contraste) / SE(contraste)
#   t
#   p_valor <- 2 * pt(-abs(t), df = degf(base_design_anual))
#   p_valor # rejeita a hipótese nula de que é igual, mt pequeno

# 6) raca -----------------------------------------------------------------


## total ----

total_ST_raca <- 
  svytotal(
    ~V2010_agrupada,
    design = subset(
      base_design_anual, 
      ocupacao_criativo_segundo_trabalho == "Segundo Trab Criativo" 
    ),
    na.rm = TRUE
  ) 

ic_total_ST_raca <-
  confint(
    object = total_ST_raca, 
    level = nivel_confianca
  )

total_ST_raca
ic_total_ST_raca

total_ST_raca <- as.data.frame(total_ST_raca)

tab_total_ST_raca <- 
  cbind(
    total_ST_raca,
    ic_total_ST_raca
  ) %>%  
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "V2010_agrupada")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Total" = "total",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  arrange(desc(`Total`)) %>% 
  mutate(across(where(is.numeric), round)) %>% 
  mutate(across(where(is.numeric), ~ round(.x, decimais_total)))


tab_total_ST_raca

## proporção ----

prop_ST_raca <- 
  svymean(
    ~V2010_agrupada,
    design = subset(
      base_design_anual, 
      ocupacao_criativo_segundo_trabalho == "Segundo Trab Criativo" 
    ),
    na.rm = TRUE
  )

ic_prop_ST_raca<-
  confint(
    object = prop_ST_raca, 
    level = nivel_confianca
  )

prop_ST_raca
ic_prop_ST_raca

prop_ST_raca <- as.data.frame(prop_ST_raca)

tab_prop_ST_raca <- 
  cbind(
    prop_ST_raca,
    ic_prop_ST_raca
  ) %>%  
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "V2010_agrupada")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Proporção" = "mean",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))


tab_prop_ST_raca

## teste -----
# prop_sexo_ES_teste <-
#     svymean(
#       ~factor(V2010_agrupada),
#       design = subset(
#         base_design_anual,
#         ocupacao_criativo_segundo_trabalho == "Segundo Trab Criativo"
#       ),
#       na.rm = TRUE
#     )
#   prop_sexo_ES_teste
# 
#   contraste <- svycontrast(
#     prop_sexo_ES_teste,
#     quote(`factor(V2010_agrupada)Negros` - `factor(V2010_agrupada)Branca`)
#   )
# 
#   coef(contraste)
#   SE(contraste)
#   t <- coef(contraste) / SE(contraste)
#   t
#   p_valor <- 2 * pt(-abs(t), df = degf(base_design_anual))
#   p_valor # rejeita a hipótese nula de que é igual, mt pequeno

# 7) rendimento -----------------------------------------------------------



# 8) horas ----------------------------------------------------------------

media_ST_horas <- 
  svymean(
    ~V4056,
    design = subset(
      base_design_anual, 
      ocupacao_criativo_segundo_trabalho == "Segundo Trab Criativo" 
    ),
    na.rm = TRUE
  ) 

ic_media_ST_horas <-
  confint(
    object = media_ST_horas, 
    level = nivel_confianca
  )

media_ST_horas
ic_media_ST_horas

media_ST_horas <- as.data.frame(media_ST_horas)

tab_media_ST_horas<- 
  cbind(
    media_ST_horas,
    ic_media_ST_horas
  ) %>%  
  as.data.frame() %>% 
  rownames_to_column() %>% 
  rename(
    "Categoria" = "rowname",
    "Média" = "mean",
    "Erro padrão" = "V4056",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  arrange(desc(`Média`)) %>% 
  mutate(across(where(is.numeric), round)) %>% 
  mutate(across(where(is.numeric), ~ round(.x, decimais_total)))


tab_media_ST_horas




# ANÁLISE -----------------------------------------------------------------
tab_total_ST_criativo
tab_prop_ST_criativo

tab_total_segmento_ST_ES
tab_prop_segmento_ST_ES

tab_total_ST_femi
tab_prop_ST_femi

tab_total_ST_raca
tab_prop_ST_raca

tab_media_ST_horas

# SAÍDA -------------------------------------------------------------------
library(openxlsx)

wb <- createWorkbook()

# Lista com nomes das tabelas
tabelas <- c(
  "tab_total_ST_criativo",
  "tab_prop_ST_criativo",
  
  "tab_total_segmento_ST_ES",
  "tab_prop_segmento_ST_ES",
  
  "tab_total_ST_femi",
  "tab_prop_ST_femi",
  
  "tab_total_ST_raca",
  "tab_prop_ST_raca",
  
  "tab_media_ST_horas")

# Adicionar cada tabela como uma aba
for(tab in tabelas){
  addWorksheet(wb, tab) # criar aba
  writeData(wb, tab, get(tab)) # escrever data.frame na aba
}

caminho_ES <- "2025/significancia_novas_analises/z-saidas-tabelas/significancia_segundo_trabalho_geral.xlsx"

# Salvar arquivo Excel
saveWorkbook(wb, file = caminho_ES , overwrite = TRUE)


