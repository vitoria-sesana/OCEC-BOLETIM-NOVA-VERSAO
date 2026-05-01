


# CNAE --------------------------------------------------------------------

## total ----
total_CNAE_raca <-
  svytotal(
    x = ~ CNAE, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2010_agrupada == "Negros"
    ),
    na.rm = TRUE
  )

ic_total_CNAE_raca <- 
  confint(
    object = total_CNAE_raca,
    level = nivel_confianca
  )

total_CNAE_raca
ic_total_CNAE_raca

total_CNAE_raca <- as.data.frame(total_CNAE_raca)

tab_total_CNAE_raca <- 
  cbind(
    total_CNAE_raca,
    ic_total_CNAE_raca
  ) %>%  
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "CNAE")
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


## proporção ----
prop_CNAE_raca <-
  svymean(
    x = ~ CNAE, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2010_agrupada == "Negros"
    ),
    na.rm = TRUE
  )

ic_prop_CNAE_raca <- 
  confint(
    object = prop_CNAE_raca,
    level = nivel_confianca
  )

prop_CNAE_raca
ic_prop_CNAE_raca

prop_CNAE_raca <- as.data.frame(prop_CNAE_raca)

tab_prop_CNAE_raca <- 
  cbind(
    prop_CNAE_raca,
    ic_prop_CNAE_raca
  ) %>%  
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "CNAE")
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



# 2) Segmentos --------------

## total ----

total_ocupados_segmentos_raca <- 
  svytotal(
    ~Segmento_Criativo_Agrupado,
    design = subset(
      base_design_anual, 
      VD4002 == "1" & 
        ocupacao_criativo == "Criativo" & 
        V2010_agrupada == "Negros"
    ),
    na.rm = TRUE
  )

ic_total_ocupados_segmentos_raca<-
  confint(
    object = total_ocupados_segmentos_raca, 
    level = nivel_confianca
  )

total_ocupados_segmentos_raca
ic_total_ocupados_segmentos_raca

total_ocupados_segmentos_raca <- as.data.frame(total_ocupados_segmentos_raca)

tab_total_segmento_raca <- 
  cbind(
    total_ocupados_segmentos_raca,
    ic_total_ocupados_segmentos_raca
  ) %>%  
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "Segmento_Criativo_Agrupado")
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

## proporção ----

prop_ocupados_segmentos_raca <- 
  svymean(
    ~Segmento_Criativo_Agrupado,
    design = subset(
      base_design_anual, 
      VD4002 == "1" & 
        ocupacao_criativo == "Criativo" &
        V2010_agrupada == "Negros"
    ),
    na.rm = TRUE
  )

ic_prop_ocupados_segmentos_raca<-
  confint(
    object = prop_ocupados_segmentos_raca, 
    level = nivel_confianca
  )

prop_ocupados_segmentos_raca
ic_prop_ocupados_segmentos_raca

prop_ocupados_segmentos_raca <- as.data.frame(prop_ocupados_segmentos_raca)

tab_prop_segmento_raca <- 
  cbind(
    prop_ocupados_segmentos_raca,
    ic_prop_ocupados_segmentos_raca
  ) %>%  
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "Segmento_Criativo_Agrupado")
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


#3) Renda geral-------------------------------------------------------------------

## média -----
media_rendimento_raca <-
  svymean(
    x = ~ VD4016, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" &
        V2010_agrupada == "Negros"
    ),
    na.rm = TRUE
  )

ic_media_rendimento_raca <- 
  confint(
    object = media_rendimento_raca,
    level = nivel_confianca
  )

media_rendimento_raca
ic_media_rendimento_raca

media_rendimento_raca <- as.data.frame(media_rendimento_raca)

tab_rendimento_raca <- 
  cbind(
    media_rendimento_raca,
    ic_media_rendimento_raca
  ) %>% 
  as.data.frame() %>% 
  rownames_to_column() %>% 
  # mutate(
  #   rowname = 
  #     stringr::str_remove(
  #       string = rowname, 
  #       pattern = "Segmento_Criativo_Agrupado")
  # ) %>% 
  rename(
    "Categoria" = "rowname",
    "Rendimento médio" = "mean",
    "Erro padrão" = "VD4016",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  mutate(Categoria = 
           ifelse(Categoria == "VD4016", "Rendimento", "Categoria")) 

tab_rendimento_raca


#4) Formalidade -------------------------------------------------------------

## total ----
total_formalidade_raca <-
  svytotal(
    x = ~ formalidade, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2010_agrupada == "Negros" 
    ),
    na.rm = TRUE
  )

ic_total_formalidade_raca <- 
  confint(
    object = total_formalidade_raca,
    level = nivel_confianca
  )

total_formalidade_raca
ic_total_formalidade_raca

total_formalidade_raca <- as.data.frame(total_formalidade_raca)

tab_total_formalidade_raca <- 
  cbind(
    total_formalidade_raca,
    ic_total_formalidade_raca
  ) %>%  
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "formalidade")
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


## proporção ----
prop_formalidade_raca <-
  svymean(
    x = ~ formalidade, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2010_agrupada == "Negros"
    ),
    na.rm = TRUE
  )

ic_prop_formalidade_raca <- 
  confint(
    object = prop_formalidade_raca,
    level = nivel_confianca
  )

prop_formalidade_raca
ic_prop_formalidade_raca

prop_formalidade_raca <- as.data.frame(prop_formalidade_raca)

tab_prop_formalidade_raca <- 
  cbind(
    prop_formalidade_raca,
    ic_prop_formalidade_raca
  ) %>%  
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "formalidade")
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


## teste de proporção ----

# prop_formalidade_raca_Teste <-
#   svymean(
#     ~factor(formalidade),
#     design = subset(
#       base_design_anual,
#       VD4002 == "1" & V2010_agrupada == "Negros" &
#         ocupacao_criativo == "Criativo"
#     ),
#     na.rm = TRUE
#   )
# prop_formalidade_raca_Teste
# 
# contraste <- svycontrast(
#   prop_formalidade_raca_Teste,
#   quote(`factor(formalidade)Formal` - `factor(formalidade)Informal`)
# )
# 
# coef(contraste)
# SE(contraste)
# t <- coef(contraste) / SE(contraste)
# t
# p_valor <- 2 * pt(-abs(t), df = degf(base_design_anual))
# p_valor # rejeita a hipótese nula de que é normal


# 4) Sexo ---------------------------------------------------

## total ----

total_sexo_raca <-
  svytotal(
    ~V2007,
    design = subset(
      base_design_anual,
      VD4002 == "1" & V2010_agrupada == "Negros" &
        ocupacao_criativo == "Criativo"
    ),
    na.rm = TRUE
  )

ic_total_sexo_raca <-
  confint(
    object = total_sexo_raca,
    level = nivel_confianca
  )

total_sexo_raca
ic_total_sexo_raca

total_sexo_raca <- as.data.frame(total_sexo_raca)

tab_total_sexo_raca <-
  cbind(
    total_sexo_raca,
    ic_total_sexo_raca
  ) %>%
  as.data.frame() %>%
  rownames_to_column() %>%
  mutate(
    rowname =
      stringr::str_remove(
        string = rowname,
        pattern = "V2007"),
    # rowname = case_when(
    #   rowname == 1 ~ "Homem",
    #   rowname == 2 ~ "Mulher",
    #   .default = NA
    # )
  ) %>%
  rename(
    "Categoria" = "rowname",
    "Total" = "total",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  )%>% 
  arrange(desc(`Total`)) %>% 
  mutate(across(where(is.numeric), round)) %>% 
  mutate(across(where(is.numeric), ~ round(.x, decimais_prop)))

## proporção ----

prop_sexo_raca <-
  svymean(
    ~V2007,
    design = subset(
      base_design_anual,
      VD4002 == "1" & V2010_agrupada == "Negros" &
        ocupacao_criativo == "Criativo"
    ),
    na.rm = TRUE
  )

ic_prop_sexo_raca <-
  confint(
    object = prop_sexo_raca,
    level = nivel_confianca
  )


prop_sexo_raca
ic_prop_sexo_raca

prop_sexo_raca <- as.data.frame(prop_sexo_raca)

tab_prop_sexo_raca <-
  cbind(
    prop_sexo_raca,
    ic_prop_sexo_raca
  ) %>%
  as.data.frame() %>%
  rownames_to_column() %>%
  mutate(
    rowname =
      stringr::str_remove(
        string = rowname,
        pattern = "V2007"),
    # rowname = case_when(
    #   rowname == 1 ~ "Homem",
    #   rowname == 2 ~ "Mulher",
    #   .default = NA
    # )
  ) %>%
  rename(
    "Categoria" = "rowname",
    "Proporção" = "mean",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  )%>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

## teste de proporção ----

# prop_sexo_raca_teste <-
#   svymean(
#     ~factor(V2007),
#     design = subset(
#       base_design_anual,
#       VD4002 == "1" & V2010_agrupada == "Negros" &
#         ocupacao_criativo == "Criativo"
#     ),
#     na.rm = TRUE
#   )
# prop_sexo_raca_teste
# 
# contraste <- svycontrast(
#   prop_sexo_raca_teste,
#   quote(`factor(V2007)1` - `factor(V2007)2`)
# )
# 
# coef(contraste)
# SE(contraste)
# t <- coef(contraste) / SE(contraste)
# t
# p_valor <- 2 * pt(-abs(t), df = degf(base_design_anual))
# p_valor # não rejeita a hipótese nula de que é normal


# 5) Cor/raça -------------------------------------------------------------

# ## total ----
# 
# total_raca_raca <-
#   svytotal(
#     x = ~ V2010, 
#     design = subset(
#       base_design_anual,
#       ocupacao_criativo == "Criativo" &
#         VD4002 == "1" & V2010_agrupada == "Negros"
#     ),
#     na.rm = TRUE
#   )
# 
# ic_total_raca_raca <- 
#   confint(
#     object = total_raca_raca,
#     level = nivel_confianca
#   )
# 
# total_raca_raca
# ic_total_raca_raca
# 
# total_raca_raca <- as.data.frame(total_raca_raca)
# 
# tab_total_raca_raca <- 
#   cbind(
#     total_raca_raca,
#     ic_total_raca_raca
#   ) %>% 
#   as.data.frame() %>% 
#   rownames_to_column() %>% 
#   mutate(
#     rowname = 
#       stringr::str_remove(
#         string = rowname, 
#         pattern = "V2010"),
#     rowname = case_when(
#       rowname == 1 ~ "Branca",
#       rowname == 2 ~ "Preta",
#       rowname == 3 ~ "Amarela",
#       rowname == 4 ~ "Parda",
#       rowname == 5 ~ "Indígena",
#       rowname == 9 ~ "Ignorado",
#       .default = NA
#     )
#   ) %>% 
#   rename(
#     "Categoria" = "rowname",
#     "Total" = "total",
#     "Erro padrão" = "SE",
#     "Limite inferior" = "5 %",
#     "Limite superior" = "95 %"
#   ) 
# 
# tab_total_raca_raca 
# 
# ## proporção ----
# 
# prop_raca_raca <-
#   svymean(
#     x = ~ V2010, 
#     design = subset(
#       base_design_anual,
#       ocupacao_criativo == "Criativo" &
#         VD4002 == "1" & V2010_agrupada == "Negros"
#     ),
#     na.rm = TRUE
#   )
# 
# ic_prop_raca_raca <- 
#   confint(
#     object = prop_raca_raca,
#     level = nivel_confianca
#   )
# 
# prop_raca_raca
# ic_prop_raca_raca
# 
# prop_raca_raca <- as.data.frame(prop_raca_raca)
# 
# tab_prop_raca_raca <- 
#   cbind(
#     prop_raca_raca,
#     ic_prop_raca_raca
#   ) %>% 
#   as.data.frame() %>% 
#   rownames_to_column() %>% 
#   mutate(
#     rowname = 
#       stringr::str_remove(
#         string = rowname, 
#         pattern = "V2010"),
#     rowname = case_when(
#       rowname == 1 ~ "Branca",
#       rowname == 2 ~ "Preta",
#       rowname == 3 ~ "Amarela",
#       rowname == 4 ~ "Parda",
#       rowname == 5 ~ "Indígena",
#       rowname == 9 ~ "Ignorado",
#       .default = NA
#     )
#   ) %>% 
#   arrange(-mean) %>% 
#   rename(
#     "Categoria" = "rowname",
#     "Proporção" = "mean",
#     "Erro padrão" = "SE",
#     "Limite inferior" = "5 %",
#     "Limite superior" = "95 %"
#   ) 
# 
# tab_prop_raca_raca 

# 6) Posição na ocupação --------------------------------------------------

## total ---------

total_posicao_raca <-
  svytotal(
    x = ~ VD4008, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2010_agrupada == "Negros"
    ),
    na.rm = TRUE
  )


ic_total_posicao_raca <- 
  confint(
    object = total_posicao_raca,
    level = nivel_confianca
  )

total_posicao_raca
ic_total_posicao_raca

total_posicao_raca <- as.data.frame(total_posicao_raca)

tab_total_posicao_raca <- 
  cbind(
    total_posicao_raca,
    ic_total_posicao_raca
  ) %>%
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "VD4008"),
    rowname = case_when(
      rowname == 1 ~ "Empregado no setor privado",
      rowname == 2 ~ "Trabalhador doméstico",
      rowname == 3 ~ "Empregado no setor público",
      rowname == 4 ~ "Empregador",
      rowname == 5 ~ "Conta-própria",
      rowname == 6 ~ "Trabalhador familiar auxiliar",
      .default = NA
    )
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

tab_total_posicao_raca

## proporção ---------

prop_posicao_raca <-
  svymean(
    x = ~ VD4008, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2010_agrupada == "Negros"
    ),
    na.rm = TRUE
  )


ic_prop_posicao_raca <- 
  confint(
    object = prop_posicao_raca,
    level = nivel_confianca
  )


prop_posicao_raca <- as.data.frame(prop_posicao_raca)

tab_prop_posicao_raca <- 
  cbind(
    prop_posicao_raca,
    ic_prop_posicao_raca
  ) %>%
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "VD4008"),
    rowname = case_when(
      rowname == 1 ~ "Empregado no setor privado",
      rowname == 2 ~ "Trabalhador doméstico",
      rowname == 3 ~ "Empregado no setor público",
      rowname == 4 ~ "Empregador",
      rowname == 5 ~ "Conta-própria",
      rowname == 6 ~ "Trabalhador familiar auxiliar",
      .default = NA
    )
  ) %>% 
  arrange(-mean) %>% 
  rename(
    "Categoria" = "rowname",
    "Proporção" = "mean",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

tab_prop_posicao_raca

# 7) Nível de instrução ---------------------------------------------------

## total ----

total_instrucao_raca <-
  svytotal(
    x = ~ VD3004, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2010_agrupada == "Negros"
    ),
    na.rm = TRUE
  )


ic_total_instrucao_raca <- 
  confint(
    object = total_instrucao_raca,
    level = nivel_confianca
  )


total_instrucao_raca <- as.data.frame(total_instrucao_raca)

tab_total_instrucao_raca <- 
  cbind(
    total_instrucao_raca,
    ic_total_instrucao_raca
  ) %>%
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "VD3004"),
    rowname = case_when(
      rowname == 1 ~ "Sem instrução",
      rowname == 2 ~ "Fundamental incompleto",
      rowname == 3 ~ "Fundamental completo",
      rowname == 4 ~ "Médio incompleto",
      rowname == 5 ~ "Médio completo",
      rowname == 6 ~ "Superior incompleto",
      rowname == 7 ~ "Superior completo",
      .default = NA
    )
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Total" = "total",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  mutate(across(where(is.numeric), round)) %>% 
  mutate(across(where(is.numeric), ~ round(.x, decimais_prop)))

tab_total_instrucao_raca


## proporção -----

prop_instrucao_raca <-
  svymean(
    x = ~ VD3004, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2010_agrupada == "Negros"
    ),
    na.rm = TRUE
  )


ic_prop_instrucao_raca <- 
  confint(
    object = prop_instrucao_raca,
    level = nivel_confianca
  )


prop_instrucao_raca <- as.data.frame(prop_instrucao_raca)

tab_prop_instrucao_raca <- 
  cbind(
    prop_instrucao_raca,
    ic_prop_instrucao_raca
  ) %>%
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "VD3004"),
    rowname = case_when(
      rowname == 1 ~ "Sem instrução",
      rowname == 2 ~ "Fundamental incompleto",
      rowname == 3 ~ "Fundamental completo",
      rowname == 4 ~ "Médio incompleto",
      rowname == 5 ~ "Médio completo",
      rowname == 6 ~ "Superior incompleto",
      rowname == 7 ~ "Superior completo",
      .default = NA
    )
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Proporção" = "mean",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  )%>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

tab_prop_instrucao_raca



# 8) Idade ----------------------------------------------------------------

idade_media_raca <-
  svymean(
    x = ~ V2009, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & 
        V2010_agrupada == "Negros"
    ),
    na.rm = TRUE
  )

ic_idade_media_raca <- 
  confint(
    object = idade_media_raca,
    level = nivel_confianca
  )

idade_media_raca
ic_idade_media_raca

idade_media_raca <- as.data.frame(idade_media_raca)

tab_idade_media_raca <- 
  cbind(
    idade_media_raca,
    ic_idade_media_raca
  ) %>%  
  as.data.frame() %>% 
  rownames_to_column() %>% 
  rename(
    "Categoria" = "rowname",
    "Media" = "mean",
    "Erro padrão" = "V2009",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>%
  mutate(Categoria = 
           ifelse(Categoria == "V2009", "Idade", "Categoria")) %>%
  mutate(across(where(is.numeric), ~ round(.x, decimais_total)))



# ANÁLISE -----------------------------------------------------------------
tab_total_CNAE_raca
tab_prop_CNAE_raca

tab_total_segmento_raca
tab_prop_segmento_raca

tab_rendimento_raca

tab_total_formalidade_raca
tab_prop_formalidade_raca

tab_total_sexo_raca
tab_prop_sexo_raca

# tab_total_raca_raca
# tab_prop_raca_raca

tab_total_posicao_raca
tab_prop_posicao_raca

tab_total_instrucao_raca
tab_prop_instrucao_raca

tab_idade_media_raca

# SAÍDA -------------------------------------------------------------------
library(openxlsx)

wb_raca <- createWorkbook()

# Lista com nomes das tabelas
tabelas_raca <- c(
  "tab_total_CNAE_raca",
  "tab_prop_CNAE_raca",
  "tab_total_segmento_raca", "tab_prop_segmento_raca",
  "tab_rendimento_raca",
  "tab_total_formalidade_raca", "tab_prop_formalidade_raca",
  "tab_total_sexo_raca", "tab_prop_sexo_raca",
  # "tab_total_raca_raca", "tab_prop_raca_raca",
  "tab_total_posicao_raca", "tab_prop_posicao_raca",
  "tab_total_instrucao_raca", "tab_prop_instrucao_raca", 
  "tab_idade_media_raca")

# Adicionar cada tabela como uma aba
for(tab in tabelas_raca){
  addWorksheet(wb_raca, sheetName = tab)    # nome da aba = nome da tabela
  writeData(wb_raca, sheet = tab, get(tab)) # escreve o data.frame
}

caminho_raca <- "2025/significancia_novas_analises/z-saidas-tabelas/significancia_raca.xlsx"

# Salvar arquivo Excel
saveWorkbook(wb_raca, file = caminho_raca , overwrite = TRUE)



