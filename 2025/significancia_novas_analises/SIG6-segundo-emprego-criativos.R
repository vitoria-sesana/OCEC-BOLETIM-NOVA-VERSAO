
# 1) Criativos com Segundo trabalho ---------------------------------------

## total ----

total_criativos_com_ST <- 
  svytotal(
    ~ com_outros_trabalhos,
    design = subset(base_design_anual, 
                    ocupacao_criativo == "Criativo" & VD4002 == "1"),
    na.rm = TRUE
  )

ic_total_criativos_com_ST <-
  confint(
    object = total_criativos_com_ST, 
    level = nivel_confianca
  )

total_criativos_com_ST 
ic_total_criativos_com_ST

total_criativos_com_ST <- as.data.frame(total_criativos_com_ST)

tab_total_criativos_com_ST <- 
  cbind(
    total_criativos_com_ST,
    ic_total_criativos_com_ST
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
  

tab_total_criativos_com_ST

## proporção ----

prop_criativos_com_ST <- 
  svymean(
    ~ com_outros_trabalhos,
    design = subset(base_design_anual, ocupacao_criativo == "Criativo" & VD4002 == "1"),
    na.rm = TRUE
  )

ic_prop_criativos_com_ST <-
  confint(
    object = prop_criativos_com_ST, 
    level = nivel_confianca
  )

prop_criativos_com_ST 
ic_prop_criativos_com_ST

prop_criativos_com_ST <- as.data.frame(prop_criativos_com_ST)

tab_prop_criativos_com_ST <- 
  cbind(
    prop_criativos_com_ST,
    ic_prop_criativos_com_ST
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
    "Proporção" = "mean",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  )  %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

tab_prop_criativos_com_ST


# segmento ----------------------------------------------------------------

## total ----
# 
# total_criativos_com_ST_seg <- 
#   svytotal(
#     ~ Segmento_Criativo_Agrupado,
#     design = subset(base_design_anual, 
#                     ocupacao_criativo == "Criativo" & 
#                       VD4002 == "1" & 
#                       com_outros_trabalhos == "2 ou mais trabalhos"),
#     na.rm = TRUE
#   )
# 
# ic_total_criativos_com_ST_seg <-
#   confint(
#     object = total_criativos_com_ST_seg, 
#     level = nivel_confianca
#   )
# 
# total_criativos_com_ST_seg 
# ic_total_criativos_com_ST_seg
# 
# total_criativos_com_ST_seg <- as.data.frame(total_criativos_com_ST_seg)
# 
# tab_total_criativos_com_ST_seg <- 
#   cbind(
#     total_criativos_com_ST_seg,
#     ic_total_criativos_com_ST_seg
#   ) %>% 
#   as.data.frame() %>% 
#   rownames_to_column() %>% 
#   mutate(
#     rowname = 
#       stringr::str_remove(
#         string = rowname, 
#         pattern = "Segmento_Criativo_Agrupado")
#   ) %>% 
#   rename(
#     "Categoria" = "rowname",
#     "Total" = "total",
#     "Erro padrão" = "SE",
#     "Limite inferior" = "5 %",
#     "Limite superior" = "95 %"
#   ) %>% 
#   arrange(desc(`Total`)) %>% 
#   mutate(across(where(is.numeric), round)) %>% 
#   mutate(across(where(is.numeric), ~ round(.x, decimais_prop)))
# 
# 
# tab_total_criativos_com_ST_seg
# 
## proporção ----
# 
# prop_criativos_com_ST_seg <- 
#   svymean(
#     ~ Segmento_Criativo_Agrupado,
#     design = subset(base_design_anual, 
#                     ocupacao_criativo == "Criativo" & 
#                       VD4002 == "1" & 
#                       com_outros_trabalhos == "2 ou mais trabalhos"),
#     na.rm = TRUE
#   )
# 
# 
# ic_prop_criativos_com_ST_seg <-
#   confint(
#     object = prop_criativos_com_ST_seg, 
#     level = nivel_confianca
#   )
# 
# prop_criativos_com_ST_seg 
# ic_prop_criativos_com_ST_seg
# 
# prop_criativos_com_ST_seg <- as.data.frame(prop_criativos_com_ST_seg)
# 
# tab_prop_criativos_com_ST_seg <- 
#   cbind(
#     prop_criativos_com_ST_seg,
#     ic_prop_criativos_com_ST_seg
#   ) %>% 
#   as.data.frame() %>% 
#   rownames_to_column() %>% 
#   mutate(
#     rowname = 
#       stringr::str_remove(
#         string = rowname, 
#         pattern = "Segmento_Criativo_Agrupado")
#   ) %>% 
#   rename(
#     "Categoria" = "rowname",
#     "Proporção" = "mean",
#     "Erro padrão" = "SE",
#     "Limite inferior" = "5 %",
#     "Limite superior" = "95 %"
#   )  %>% 
#   arrange(desc(`Proporção`)) %>% 
#   mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))
# 
# tab_prop_criativos_com_ST_seg


# 2) Trabalhadores principais sexo -------------------------------------------

## total ----

total_criativos_com_ST_femi <- 
  svytotal(
    ~ V2007,
    design = subset(base_design_anual, 
                    ocupacao_criativo == "Criativo" & 
                      VD4002 == "1" & 
                      com_outros_trabalhos == "2 ou mais trabalhos"),
    na.rm = TRUE
  )

ic_total_criativos_com_ST_femi <-
  confint(
    object = total_criativos_com_ST_femi, 
    level = nivel_confianca
  )

total_criativos_com_ST_femi 
ic_total_criativos_com_ST_femi

total_criativos_com_ST_femi <- as.data.frame(total_criativos_com_ST_femi)

tab_total_criativos_com_ST_femi <- 
  cbind(
    total_criativos_com_ST_femi,
    ic_total_criativos_com_ST_femi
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
  mutate(across(where(is.numeric), ~ round(.x, decimais_prop)))


tab_total_criativos_com_ST_femi

## proporção ----

prop_criativos_com_ST_femi <- 
  svymean(
    ~ V2007,
    design = subset(base_design_anual, 
                    ocupacao_criativo == "Criativo" & 
                      VD4002 == "1" & 
                      com_outros_trabalhos == "2 ou mais trabalhos"),
    na.rm = TRUE
  )


ic_prop_criativos_com_ST_femi <-
  confint(
    object = prop_criativos_com_ST_femi, 
    level = nivel_confianca
  )

prop_criativos_com_ST_femi 
ic_prop_criativos_com_ST_femi

prop_criativos_com_ST_femi <- as.data.frame(prop_criativos_com_ST_femi)

tab_prop_criativos_com_ST_femi <- 
  cbind(
    prop_criativos_com_ST_femi,
    ic_prop_criativos_com_ST_femi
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
  )  %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

tab_prop_criativos_com_ST_femi

## teste -----
# prop_sexo_ES_teste <-
#     svymean(
#       ~ factor(V2007),
#       design = subset(base_design_anual, 
#                       ocupacao_criativo == "Criativo" & 
#                         VD4002 == "1" & 
#                         com_outros_trabalhos == "2 ou mais trabalhos"),
#       na.rm = TRUE
#     )
#   prop_sexo_ES_teste
# 
#   contraste <- svycontrast(
#     prop_sexo_ES_teste,
#     quote(`factor(V2007)Masculino` - `factor(V2007)Feminino`)
#   )
# 
#   coef(contraste)
#   SE(contraste)
#   t <- coef(contraste) / SE(contraste)
#   t
#   p_valor <- 2 * pt(-abs(t), df = degf(base_design_anual))
#   p_valor # não rejeita a hipótese nula de que é igual, mt grande


# 3) Trabalhadores principais raca -------------------------------------------

## total ----

total_criativos_com_ST_raca <- 
  svytotal(
    ~ V2010_agrupada,
    design = subset(base_design_anual, 
                    ocupacao_criativo == "Criativo" & 
                      VD4002 == "1" & 
                      com_outros_trabalhos == "2 ou mais trabalhos"),
    na.rm = TRUE
  )

ic_total_criativos_com_ST_raca <-
  confint(
    object = total_criativos_com_ST_raca, 
    level = nivel_confianca
  )

total_criativos_com_ST_raca 
ic_total_criativos_com_ST_raca

total_criativos_com_ST_raca <- as.data.frame(total_criativos_com_ST_raca)

tab_total_criativos_com_ST_raca <- 
  cbind(
    total_criativos_com_ST_raca,
    ic_total_criativos_com_ST_raca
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
  mutate(across(where(is.numeric), ~ round(.x, decimais_prop)))


tab_total_criativos_com_ST_raca

## proporção ----

prop_criativos_com_ST_raca <- 
  svymean(
    ~ V2010_agrupada,
    design = subset(base_design_anual, 
                    ocupacao_criativo == "Criativo" & 
                      VD4002 == "1" & 
                      com_outros_trabalhos == "2 ou mais trabalhos"),
    na.rm = TRUE
  )


ic_prop_criativos_com_ST_raca <-
  confint(
    object = prop_criativos_com_ST_raca, 
    level = nivel_confianca
  )

prop_criativos_com_ST_raca 
ic_prop_criativos_com_ST_raca

prop_criativos_com_ST_raca <- as.data.frame(prop_criativos_com_ST_raca)

tab_prop_criativos_com_ST_raca <- 
  cbind(
    prop_criativos_com_ST_raca,
    ic_prop_criativos_com_ST_raca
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
  )  %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

tab_prop_criativos_com_ST_raca

## teste -----
# prop_sexo_ES_teste <-
#     svymean(
#       ~factor(V2010_agrupada),
#       design = subset(base_design_anual, 
#                       ocupacao_criativo == "Criativo" & 
#                         VD4002 == "1" & 
#                         com_outros_trabalhos == "2 ou mais trabalhos"),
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
#   p_valor # não rejeita a hipótese nula de que é igual, mt grande


# horas -------------------------------------------------------------------

  media_ST_criativos_horas <- 
    svymean(
      ~V4056,
      design = subset(
        base_design_anual, 
        ocupacao_criativo == "Criativo" & 
          VD4002 == "1" & 
        ocupacao_criativo_segundo_trabalho == "Segundo Trab Criativo" 
      ),
      na.rm = TRUE
    ) 
  
  ic_media_ST_criativos_horas <-
    confint(
      object = media_ST_criativos_horas, 
      level = nivel_confianca
    )
  
  media_ST_criativos_horas
  ic_media_ST_criativos_horas
  
  media_ST_criativos_horas <- as.data.frame(media_ST_criativos_horas)
  
  tab_media_ST_criativos_horas <- as.data.frame(media_ST_criativos_horas)
  
  tab_media_ST_criativos_horas <- 
    cbind(
      media_ST_criativos_horas,
      ic_media_ST_criativos_horas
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
    mutate(across(where(is.numeric), ~ round(.x, decimais_total))) %>% 
    mutate(Categoria = 
             ifelse(Categoria == "V4056", "Horas trabalhadas", "Categoria"))
  
  
  tab_media_ST_criativos_horas

  # rendimento --------------------------------------------------------------

## média -----
# media_rendimento_ST_criativos <-
#   svymean(
#     x = ~ VD4016, 
#     design = subset(
#       base_design_anual,
#       ocupacao_criativo == "Criativo" &
#         VD4002 == "1" &
#         com_outros_trabalhos == "2 ou mais trabalhos"
#     ),
#     na.rm = TRUE
#   )
# 
# ic_media_rendimento_ST_criativos <- 
#   confint(
#     object = media_rendimento_ST_criativos,
#     level = nivel_confianca
#   )
# 
# media_rendimento_ST_criativos
# ic_media_rendimento_ST_criativos
# 
# media_rendimento_ST_criativos <- as.data.frame(media_rendimento_ST_criativos)
# 
# tab_rendimento_ST_criativos <- 
#   cbind(
#     media_rendimento_ST_criativos,
#     ic_media_rendimento_ST_criativos
#   ) %>% 
#   as.data.frame() %>% 
#   rownames_to_column() %>% 
#   # mutate(
#   #   rowname = 
#   #     stringr::str_remove(
#   #       string = rowname, 
#   #       pattern = "Segmento_Criativo_Agrupado")
#   # ) %>% 
#   rename(
#     "Categoria" = "rowname",
#     "Rendimento médio" = "mean",
#     "Erro padrão" = "VD4016",
#     "Limite inferior" = "5 %",
#     "Limite superior" = "95 %"
#   ) %>% 
#   select(-Categoria)
# 
# tab_rendimento_ST_criativos
# 

# Idade ----------------------------------------------------------------

## media ----- 
# idade_media_ST_criativos <-
#   svymean(
#     x = ~ V2009, 
#     design = subset(
#       base_design_anual,
#       ocupacao_criativo == "Criativo" &
#         VD4002 == "1" &
#         com_outros_trabalhos == "2 ou mais trabalhos"
#     ),
#     na.rm = TRUE
#   )
# 
# ic_idade_media_ST_criativos <- 
#   confint(
#     object = idade_media_ST_criativos,
#     level = nivel_confianca
#   )
# 
# idade_media_ST_criativos
# ic_idade_media_ST_criativos
# 
# idade_media_ST_criativos <- as.data.frame(idade_media_ST_criativos)
# 
# tab_idade_media_ST_criativos <- 
#   cbind(
#     idade_media_ST_criativos,
#     ic_idade_media_ST_criativos
#   ) %>%  
#   as.data.frame() %>% 
#   rownames_to_column() %>% 
#   rename(
#     "Categoria" = "rowname",
#     "Media" = "mean",
#     "Erro padrão" = "V2009",
#     "Limite inferior" = "5 %",
#     "Limite superior" = "95 %"
#   ) 
# 
# tab_idade_media_ST_criativos

# ANÁLISE -----------------------------------------------------------------


tab_total_criativos_com_ST
tab_prop_criativos_com_ST

tab_total_criativos_com_ST_femi
tab_prop_criativos_com_ST_femi

tab_total_criativos_com_ST_raca
tab_prop_criativos_com_ST_raca

tab_media_ST_criativos_horas
# SAÍDA -------------------------------------------------------------------
library(openxlsx)

wb <- createWorkbook()

# Lista com nomes das tabelas
tabelas <- c(
  "tab_total_criativos_com_ST",
  "tab_prop_criativos_com_ST",
  
  "tab_total_criativos_com_ST_femi",
  "tab_prop_criativos_com_ST_femi",
  
  "tab_total_criativos_com_ST_raca",
  "tab_prop_criativos_com_ST_raca",
  
  "tab_media_ST_criativos_horas"
  )

# Adicionar cada tabela como uma aba
for(tab in tabelas){
  addWorksheet(wb, tab) # criar aba
  writeData(wb, tab, get(tab)) # escrever data.frame na aba
}

caminho_ST_criativos <- "2025/significancia_novas_analises/z-saidas-tabelas/significancia_segundo_trabalho_ST_criativos.xlsx"

# Salvar arquivo Excel
saveWorkbook(wb, file = caminho_ST_criativos , overwrite = TRUE)



