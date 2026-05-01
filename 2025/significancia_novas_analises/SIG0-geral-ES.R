# CNAE --------------------------------------------------------------------

## total ----
total_CNAE_ES <-
  svytotal(
    x = ~ CNAE, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1"
    ),
    na.rm = TRUE
  )

ic_total_CNAE_ES <- 
  confint(
    object = total_CNAE_ES,
    level = nivel_confianca
  )

total_CNAE_ES
ic_total_CNAE_ES

total_CNAE_ES <- as.data.frame(total_CNAE_ES)

tab_total_CNAE_ES <- 
  cbind(
    total_CNAE_ES,
    ic_total_CNAE_ES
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
prop_CNAE_ES <-
  svymean(
    x = ~ CNAE, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1"
    ),
    na.rm = TRUE
  )

ic_prop_CNAE_ES <- 
  confint(
    object = prop_CNAE_ES,
    level = nivel_confianca
  )

prop_CNAE_ES
ic_prop_CNAE_ES

prop_CNAE_ES <- as.data.frame(prop_CNAE_ES)

tab_prop_CNAE_ES <- 
  cbind(
    prop_CNAE_ES,
    ic_prop_CNAE_ES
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
  )    %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))


# 1) Ocupados -------------------------------------------------------------------

## total ----

total_ocupados_ES <- 
  svytotal(
    ~ ocupacao_criativo,
    design = subset(base_design_anual, VD4002 == "1"),
    na.rm = TRUE
  )

ic_total_ocupados_ES <-
  confint(
    object = total_ocupados_ES, 
    level = nivel_confianca
  )

total_ocupados_ES 
ic_total_ocupados_ES

total_ocupados_ES <- as.data.frame(total_ocupados_ES)

tab_total_ocupados_ES <- 
  cbind(
    total_ocupados_ES,
    ic_total_ocupados_ES
  ) %>% 
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "ocupacao_criativo")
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


tab_total_ocupados_ES

## proporção ----

prop_ocupados_ES <- 
  svymean(
    ~ ocupacao_criativo,
    design = subset(base_design_anual, VD4002 == "1"),
    na.rm = TRUE
  )

ic_prop_ocupados_ES <-
  confint(
    object = prop_ocupados_ES, 
    level = nivel_confianca
  )

prop_ocupados_ES 
ic_prop_ocupados_ES

prop_ocupados_ES <- as.data.frame(prop_ocupados_ES)

tab_prop_ocupados_ES <- 
  cbind(
    prop_ocupados_ES,
    ic_prop_ocupados_ES
  ) %>% 
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "ocupacao_criativo")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Proporção" = "mean",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  )    %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

tab_prop_ocupados_ES

# 2) Segmentos --------------

## total ----

total_ocupados_segmentos_ES <- 
  svytotal(
    ~Segmento_Criativo_Agrupado,
    design = subset(
      base_design_anual, 
      VD4002 == "1" & 
        ocupacao_criativo == "Criativo" 
    ),
    na.rm = TRUE
  )

ic_total_ocupados_segmentos_ES<-
  confint(
    object = total_ocupados_segmentos_ES, 
    level = nivel_confianca
  )

total_ocupados_segmentos_ES
ic_total_ocupados_segmentos_ES

total_ocupados_segmentos_ES <- as.data.frame(total_ocupados_segmentos_ES)

tab_total_segmento_ES <- 
  cbind(
    total_ocupados_segmentos_ES,
    ic_total_ocupados_segmentos_ES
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

prop_ocupados_segmentos_ES <- 
  svymean(
    ~Segmento_Criativo_Agrupado,
    design = subset(
      base_design_anual, 
      VD4002 == "1" & 
        ocupacao_criativo == "Criativo" 
    ),
    na.rm = TRUE
  )

ic_prop_ocupados_segmentos_ES<-
  confint(
    object = prop_ocupados_segmentos_ES, 
    level = nivel_confianca
  )

prop_ocupados_segmentos_ES
ic_prop_ocupados_segmentos_ES

prop_ocupados_segmentos_ES <- as.data.frame(prop_ocupados_segmentos_ES)

tab_prop_segmento_ES <- 
  cbind(
    prop_ocupados_segmentos_ES,
    ic_prop_ocupados_segmentos_ES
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
  )    %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

#3) Renda geral-------------------------------------------------------------------

## média -----
media_rendimento_ES <-
  svymean(
    x = ~ VD4016, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1"
    ),
    na.rm = TRUE
  )

ic_media_rendimento_ES <- 
  confint(
    object = media_rendimento_ES,
    level = nivel_confianca
  )

media_rendimento_ES
ic_media_rendimento_ES

media_rendimento_ES <- as.data.frame(media_rendimento_ES)

tab_rendimento_ES <- 
  cbind(
    media_rendimento_ES,
    ic_media_rendimento_ES
  ) %>% 
  as.data.frame() %>% 
  rownames_to_column() %>% 
  rename(
    "Categoria" = "rowname",
    "Rendimento médio" = "mean",
    "Erro padrão" = "VD4016",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  mutate(Categoria = 
           ifelse(Categoria == "VD4016", "Rendimento", "Categoria"))

#4) Formalidade -------------------------------------------------------------

## total ----
total_formalidade_ES <-
  svytotal(
    x = ~ formalidade, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1"
    ),
    na.rm = TRUE
  )

ic_total_formalidade_ES <- 
  confint(
    object = total_formalidade_ES,
    level = nivel_confianca
  )

total_formalidade_ES
ic_total_formalidade_ES

total_formalidade_ES <- as.data.frame(total_formalidade_ES)

tab_total_formalidade_ES <- 
  cbind(
    total_formalidade_ES,
    ic_total_formalidade_ES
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
prop_formalidade_ES <-
  svymean(
    x = ~ formalidade, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1"
    ),
    na.rm = TRUE
  )

ic_prop_formalidade_ES <- 
  confint(
    object = prop_formalidade_ES,
    level = nivel_confianca
  )

prop_formalidade_ES
ic_prop_formalidade_ES

prop_formalidade_ES <- as.data.frame(prop_formalidade_ES)

tab_prop_formalidade_ES <- 
  cbind(
    prop_formalidade_ES,
    ic_prop_formalidade_ES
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
  )    %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))


## teste de proporção ----

# prop_formalidade_ES_Teste <-
#   svymean(
#     ~factor(formalidade),
#     design = subset(
#       base_design_anual,
#       VD4002 == "1" &
#         ocupacao_criativo == "Criativo"
#     ),
#     na.rm = TRUE
#   )
# prop_formalidade_ES_Teste
# 
# contraste <- svycontrast(
#   prop_formalidade_ES_Teste,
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

total_sexo_ES <- 
  svytotal(
    ~V2007,
    design = subset(
      base_design_anual, 
      VD4002 == "1" & 
        ocupacao_criativo == "Criativo" 
    ),
    na.rm = TRUE
  )

ic_total_sexo_ES <-
  confint(
    object = total_sexo_ES, 
    level = nivel_confianca
  )

total_sexo_ES
ic_total_sexo_ES

total_sexo_ES <- as.data.frame(total_sexo_ES)

tab_total_sexo_ES <- 
  cbind(
    total_sexo_ES,
    ic_total_sexo_ES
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

prop_sexo_ES <- 
  svymean(
    ~V2007,
    design = subset(
      base_design_anual, 
      VD4002 == "1" & 
        ocupacao_criativo == "Criativo" 
    ),
    na.rm = TRUE
  )

ic_prop_sexo_ES <-
  confint(
    object = prop_sexo_ES, 
    level = nivel_confianca
  )


prop_sexo_ES
ic_prop_sexo_ES

prop_sexo_ES <- as.data.frame(prop_sexo_ES)

tab_prop_sexo_ES <- 
  cbind(
    prop_sexo_ES,
    ic_prop_sexo_ES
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
  )    %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

## teste de proporção ----

# prop_sexo_ES_teste <-
#   svymean(
#     ~factor(V2007),
#     design = subset(
#       base_design_anual,
#       VD4002 == "1" &
#         ocupacao_criativo == "Criativo"
#     ),
#     na.rm = TRUE
#   )
# prop_sexo_ES_teste
# 
# contraste <- svycontrast(
#   prop_sexo_ES_teste,
#   quote(`factor(V2007)Masculino` - `factor(V2007)Feminino`)
# )
# 
# coef(contraste)
# SE(contraste)
# t <- coef(contraste) / SE(contraste)
# t
# p_valor <- 2 * pt(-abs(t), df = degf(base_design_anual))
# p_valor # não rejeita a hipótese nula de que é normal


# 5) Cor/raça -------------------------------------------------------------

## total ----

total_raca_ES <-
  svytotal(
    x = ~ V2010_agrupada, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1"
    ),
    na.rm = TRUE
  )

ic_total_raca_ES <- 
  confint(
    object = total_raca_ES,
    level = nivel_confianca
  )

total_raca_ES
ic_total_raca_ES

total_raca_ES <- as.data.frame(total_raca_ES)

tab_total_raca_ES <- 
  cbind(
    total_raca_ES,
    ic_total_raca_ES
  ) %>% 
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "V2010_agrupada"),
    # rowname = case_when(
    #   rowname == 1 ~ "Branca",
    #   rowname == 2 ~ "Preta",
    #   rowname == 3 ~ "Amarela",
    #   rowname == 4 ~ "Parda",
    #   rowname == 5 ~ "Indígena",
    #   rowname == 9 ~ "Ignorado",
    #   .default = NA
    # )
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


tab_total_raca_ES 

## proporção ----

prop_raca_ES <-
  svymean(
    x = ~ V2010_agrupada, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1"
    ),
    na.rm = TRUE
  )

ic_prop_raca_ES <- 
  confint(
    object = prop_raca_ES,
    level = nivel_confianca
  )

prop_raca_ES
ic_prop_raca_ES

prop_raca_ES <- as.data.frame(prop_raca_ES)

tab_prop_raca_ES <- 
  cbind(
    prop_raca_ES,
    ic_prop_raca_ES
  ) %>% 
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "V2010_agrupada"),
    # rowname = case_when(
    #   rowname == 1 ~ "Branca",
    #   rowname == 2 ~ "Preta",
    #   rowname == 3 ~ "Amarela",
    #   rowname == 4 ~ "Parda",
    #   rowname == 5 ~ "Indígena",
    #   rowname == 9 ~ "Ignorado",
    #   .default = NA
    # )
  ) %>% 
  arrange(-mean) %>% 
  rename(
    "Categoria" = "rowname",
    "Proporção" = "mean",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  )    %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

tab_prop_raca_ES 

# 6) Posição na ocupação --------------------------------------------------

## total ---------

total_posicao_ES <-
  svytotal(
    x = ~ VD4008, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1"
    ),
    na.rm = TRUE
  )


ic_total_posicao_ES <- 
  confint(
    object = total_posicao_ES,
    level = nivel_confianca
  )

total_posicao_ES
ic_total_posicao_ES

total_posicao_ES <- as.data.frame(total_posicao_ES)

tab_total_posicao_ES <- 
  cbind(
    total_posicao_ES,
    ic_total_posicao_ES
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


tab_total_posicao_ES

## proporção ---------

prop_posicao_ES <-
  svymean(
    x = ~ VD4008, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1"
    ),
    na.rm = TRUE
  )


ic_prop_posicao_ES <- 
  confint(
    object = prop_posicao_ES,
    level = nivel_confianca
  )


prop_posicao_ES <- as.data.frame(prop_posicao_ES)

tab_prop_posicao_ES <- 
  cbind(
    prop_posicao_ES,
    ic_prop_posicao_ES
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
  )    %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

tab_prop_posicao_ES

# 7) Nível de instrução ---------------------------------------------------

## total ----

total_instrucao_ES <-
  svytotal(
    x = ~ VD3004, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1"
    ),
    na.rm = TRUE
  )


ic_total_instrucao_ES <- 
  confint(
    object = total_instrucao_ES,
    level = nivel_confianca
  )


total_instrucao_ES <- as.data.frame(total_instrucao_ES)

tab_total_instrucao_ES <- 
  cbind(
    total_instrucao_ES,
    ic_total_instrucao_ES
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


tab_total_instrucao_ES


## proporção -----

prop_instrucao_ES <-
  svymean(
    x = ~ VD3004, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1"
    ),
    na.rm = TRUE
  )


ic_prop_instrucao_ES <- 
  confint(
    object = prop_instrucao_ES,
    level = nivel_confianca
  )


prop_instrucao_ES <- as.data.frame(prop_instrucao_ES)

tab_prop_instrucao_ES <- 
  cbind(
    prop_instrucao_ES,
    ic_prop_instrucao_ES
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
  )    %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

tab_prop_instrucao_ES



# 8) Idade ----------------------------------------------------------------

idade_media_ES <-
  svymean(
    x = ~ V2009, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1"
    ),
    na.rm = TRUE
  )

ic_idade_media_ES <- 
  confint(
    object = idade_media_ES,
    level = nivel_confianca
  )

idade_media_ES
ic_idade_media_ES

idade_media_ES <- as.data.frame(idade_media_ES)

tab_idade_media_ES <- 
  cbind(
    idade_media_ES,
    ic_idade_media_ES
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


tab_idade_media_ES

# 9) EXTRA: Trimestral ---------------------------------------------

## total de ocupados ----

# total_ocupados_ES_trimestral <-
#   svyby(
#     ~ocupacao_criativo,
#     ~Trimestre,
#     design = subset(base_design_trimestral, VD4002 == "1"),
#     svytotal
#   )
# 
# ic_total_ocupados_ES_trimestral <-
#   confint(
#     object = total_ocupados_ES_trimestral,
#     level = nivel_confianca
#   )
# 
# total_ocupados_ES_trimestral
# ic_total_ocupados_ES_trimestral



# ANÁLISE -----------------------------------------------------------------
tab_total_CNAE_ES
tab_prop_CNAE_ES

tab_total_ocupados_ES
tab_prop_ocupados_ES

tab_total_segmento_ES
tab_prop_segmento_ES

tab_rendimento_ES

tab_total_formalidade_ES
tab_prop_formalidade_ES

tab_total_sexo_ES
tab_prop_sexo_ES

tab_total_raca_ES
tab_prop_raca_ES

tab_total_posicao_ES
tab_prop_posicao_ES

tab_total_instrucao_ES
tab_prop_instrucao_ES

tab_idade_media_ES

# SAÍDA -------------------------------------------------------------------
library(openxlsx)

wb <- createWorkbook()

# Lista com nomes das tabelas
tabelas <- c(
  "tab_total_CNAE_ES",
  "tab_prop_CNAE_ES",
  "tab_total_ocupados_ES", "tab_prop_ocupados_ES",
             "tab_total_segmento_ES", "tab_prop_segmento_ES",
             "tab_rendimento_ES",
             "tab_total_formalidade_ES", "tab_prop_formalidade_ES",
             "tab_total_sexo_ES", "tab_prop_sexo_ES",
             "tab_total_raca_ES", "tab_prop_raca_ES",
             "tab_total_posicao_ES", "tab_prop_posicao_ES",
             "tab_total_instrucao_ES", "tab_prop_instrucao_ES", "tab_idade_media_ES")

# Adicionar cada tabela como uma aba
for(tab in tabelas){
  addWorksheet(wb, tab) # criar aba
  writeData(wb, tab, get(tab)) # escrever data.frame na aba
}

caminho_ES <- "2025/significancia_novas_analises/z-saidas-tabelas/significancia_ES.xlsx"

# Salvar arquivo Excel
saveWorkbook(wb, file = caminho_ES , overwrite = TRUE)


