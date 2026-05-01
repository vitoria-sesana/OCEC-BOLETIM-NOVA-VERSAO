


# CNAE --------------------------------------------------------------------

## total ----
total_CNAE_femi <-
  svytotal(
    x = ~ CNAE, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2007 == "Feminino"
    ),
    na.rm = TRUE
  )

ic_total_CNAE_femi <- 
  confint(
    object = total_CNAE_femi,
    level = nivel_confianca
  )

total_CNAE_femi
ic_total_CNAE_femi

total_CNAE_femi <- as.data.frame(total_CNAE_femi)

tab_total_CNAE_femi <- 
  cbind(
    total_CNAE_femi,
    ic_total_CNAE_femi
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
prop_CNAE_femi <-
  svymean(
    x = ~ CNAE, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2007 == "Feminino"
    ),
    na.rm = TRUE
  )

ic_prop_CNAE_femi <- 
  confint(
    object = prop_CNAE_femi,
    level = nivel_confianca
  )

prop_CNAE_femi
ic_prop_CNAE_femi

prop_CNAE_femi <- as.data.frame(prop_CNAE_femi)

tab_prop_CNAE_femi <- 
  cbind(
    prop_CNAE_femi,
    ic_prop_CNAE_femi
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

total_ocupados_segmentos_femi <- 
  svytotal(
    ~Segmento_Criativo_Agrupado,
    design = subset(
      base_design_anual, 
      VD4002 == "1" & 
        ocupacao_criativo == "Criativo" & 
        V2007 == "Feminino"
    ),
    na.rm = TRUE
  )

ic_total_ocupados_segmentos_femi<-
  confint(
    object = total_ocupados_segmentos_femi, 
    level = nivel_confianca
  )

total_ocupados_segmentos_femi
ic_total_ocupados_segmentos_femi

total_ocupados_segmentos_femi <- as.data.frame(total_ocupados_segmentos_femi)

tab_total_segmento_femi <- 
  cbind(
    total_ocupados_segmentos_femi,
    ic_total_ocupados_segmentos_femi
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

prop_ocupados_segmentos_femi <- 
  svymean(
    ~Segmento_Criativo_Agrupado,
    design = subset(
      base_design_anual, 
      VD4002 == "1" & 
        ocupacao_criativo == "Criativo" &
        V2007 == "Feminino"
    ),
    na.rm = TRUE
  )

ic_prop_ocupados_segmentos_femi<-
  confint(
    object = prop_ocupados_segmentos_femi, 
    level = nivel_confianca
  )

prop_ocupados_segmentos_femi
ic_prop_ocupados_segmentos_femi

prop_ocupados_segmentos_femi <- as.data.frame(prop_ocupados_segmentos_femi)

tab_prop_segmento_femi <- 
  cbind(
    prop_ocupados_segmentos_femi,
    ic_prop_ocupados_segmentos_femi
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
media_rendimento_femi <-
  svymean(
    x = ~ VD4016, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" &
        V2007 == "Feminino"
    ),
    na.rm = TRUE
  )

ic_media_rendimento_femi <- 
  confint(
    object = media_rendimento_femi,
    level = nivel_confianca
  )

media_rendimento_femi
ic_media_rendimento_femi

media_rendimento_femi <- as.data.frame(media_rendimento_femi)

tab_rendimento_femi <- 
  cbind(
    media_rendimento_femi,
    ic_media_rendimento_femi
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

tab_rendimento_femi


#4) Formalidade -------------------------------------------------------------

## total ----
total_formalidade_femi <-
  svytotal(
    x = ~ formalidade, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2007 == "Feminino" 
    ),
    na.rm = TRUE
  )

ic_total_formalidade_femi <- 
  confint(
    object = total_formalidade_femi,
    level = nivel_confianca
  )

total_formalidade_femi
ic_total_formalidade_femi

total_formalidade_femi <- as.data.frame(total_formalidade_femi)

tab_total_formalidade_femi <- 
  cbind(
    total_formalidade_femi,
    ic_total_formalidade_femi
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
prop_formalidade_femi <-
  svymean(
    x = ~ formalidade, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2007 == "Feminino"
    ),
    na.rm = TRUE
  )

ic_prop_formalidade_femi <- 
  confint(
    object = prop_formalidade_femi,
    level = nivel_confianca
  )

prop_formalidade_femi
ic_prop_formalidade_femi

prop_formalidade_femi <- as.data.frame(prop_formalidade_femi)

tab_prop_formalidade_femi <- 
  cbind(
    prop_formalidade_femi,
    ic_prop_formalidade_femi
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

# prop_formalidade_femi_Teste <-
#   svymean(
#     ~factor(formalidade),
#     design = subset(
#       base_design_anual,
#       VD4002 == "1" & V2007 == "Feminino" &
#         ocupacao_criativo == "Criativo"
#     ),
#     na.rm = TRUE
#   )
# prop_formalidade_femi_Teste
# 
# contraste <- svycontrast(
#   prop_formalidade_femi_Teste,
#   quote(`factor(formalidade)Formal` - `factor(formalidade)Informal`)
# )
# 
# coef(contraste)
# SE(contraste)
# t <- coef(contraste) / SE(contraste)
# t
# p_valor <- 2 * pt(-abs(t), df = degf(base_design_anual))
# p_valor # rejeita a hipótese nula de que é normal


# # 4) Sexo ---------------------------------------------------
# 
# ## total ----
# 
# total_sexo_femi <- 
#   svytotal(
#     ~V2007,
#     design = subset(
#       base_design_anual, 
#       VD4002 == "1" & V2007 == "Feminino" & 
#         ocupacao_criativo == "Criativo" 
#     ),
#     na.rm = TRUE
#   )
# 
# ic_total_sexo_femi <-
#   confint(
#     object = total_sexo_femi, 
#     level = nivel_confianca
#   )
# 
# total_sexo_femi
# ic_total_sexo_femi
# 
# total_sexo_femi <- as.data.frame(total_sexo_femi)
# 
# tab_total_sexo_femi <- 
#   cbind(
#     total_sexo_femi,
#     ic_total_sexo_femi
#   ) %>% 
#   as.data.frame() %>% 
#   rownames_to_column() %>% 
#   mutate(
#     rowname = 
#       stringr::str_remove(
#         string = rowname, 
#         pattern = "V2007"),
#     rowname = case_when(
#       rowname == 1 ~ "Homem",
#       rowname == 2 ~ "Mulher",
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
# ## proporção ----
# 
# prop_sexo_femi <- 
#   svymean(
#     ~V2007,
#     design = subset(
#       base_design_anual, 
#       VD4002 == "1" & V2007 == "Feminino" & 
#         ocupacao_criativo == "Criativo" 
#     ),
#     na.rm = TRUE
#   )
# 
# ic_prop_sexo_femi <-
#   confint(
#     object = prop_sexo_femi, 
#     level = nivel_confianca
#   )
# 
# 
# prop_sexo_femi
# ic_prop_sexo_femi
# 
# prop_sexo_femi <- as.data.frame(prop_sexo_femi)
# 
# tab_prop_sexo_femi <- 
#   cbind(
#     prop_sexo_femi,
#     ic_prop_sexo_femi
#   ) %>% 
#   as.data.frame() %>% 
#   rownames_to_column() %>% 
#   mutate(
#     rowname = 
#       stringr::str_remove(
#         string = rowname, 
#         pattern = "V2007"),
#     rowname = case_when(
#       rowname == 1 ~ "Homem",
#       rowname == 2 ~ "Mulher",
#       .default = NA
#     )
#   ) %>% 
#   rename(
#     "Categoria" = "rowname",
#     "Proporção" = "mean",
#     "Erro padrão" = "SE",
#     "Limite inferior" = "5 %",
#     "Limite superior" = "95 %"
#   ) 

## teste de proporção ----

# prop_sexo_femi_teste <-
#   svymean(
#     ~factor(V2007),
#     design = subset(
#       base_design_anual,
#       VD4002 == "1" & V2007 == "Feminino" &
#         ocupacao_criativo == "Criativo"
#     ),
#     na.rm = TRUE
#   )
# prop_sexo_femi_teste
# 
# contraste <- svycontrast(
#   prop_sexo_femi_teste,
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

## total ----

total_raca_femi <-
  svytotal(
    x = ~ V2010_agrupada, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2007 == "Feminino"
    ),
    na.rm = TRUE
  )

ic_total_raca_femi <- 
  confint(
    object = total_raca_femi,
    level = nivel_confianca
  )

total_raca_femi
ic_total_raca_femi

total_raca_femi <- as.data.frame(total_raca_femi)

tab_total_raca_femi <- 
  cbind(
    total_raca_femi,
    ic_total_raca_femi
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

tab_total_raca_femi 

## proporção ----

prop_raca_femi <-
  svymean(
    x = ~ V2010_agrupada, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2007 == "Feminino"
    ),
    na.rm = TRUE
  )

ic_prop_raca_femi <- 
  confint(
    object = prop_raca_femi,
    level = nivel_confianca
  )

prop_raca_femi
ic_prop_raca_femi

prop_raca_femi <- as.data.frame(prop_raca_femi)

tab_prop_raca_femi <- 
  cbind(
    prop_raca_femi,
    ic_prop_raca_femi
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
  ) %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

tab_prop_raca_femi 

# 6) Posição na ocupação --------------------------------------------------

## total ---------

total_posicao_femi <-
  svytotal(
    x = ~ VD4008, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2007 == "Feminino"
    ),
    na.rm = TRUE
  )


ic_total_posicao_femi <- 
  confint(
    object = total_posicao_femi,
    level = nivel_confianca
  )

total_posicao_femi
ic_total_posicao_femi

total_posicao_femi <- as.data.frame(total_posicao_femi)

tab_total_posicao_femi <- 
  cbind(
    total_posicao_femi,
    ic_total_posicao_femi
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

tab_total_posicao_femi

## proporção ---------

prop_posicao_femi <-
  svymean(
    x = ~ VD4008, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2007 == "Feminino"
    ),
    na.rm = TRUE
  )


ic_prop_posicao_femi <- 
  confint(
    object = prop_posicao_femi,
    level = nivel_confianca
  )


prop_posicao_femi <- as.data.frame(prop_posicao_femi)

tab_prop_posicao_femi <- 
  cbind(
    prop_posicao_femi,
    ic_prop_posicao_femi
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

tab_prop_posicao_femi

# 7) Nível de instrução ---------------------------------------------------

## total ----

total_instrucao_femi <-
  svytotal(
    x = ~ VD3004, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2007 == "Feminino"
    ),
    na.rm = TRUE
  )


ic_total_instrucao_femi <- 
  confint(
    object = total_instrucao_femi,
    level = nivel_confianca
  )


total_instrucao_femi <- as.data.frame(total_instrucao_femi)

tab_total_instrucao_femi <- 
  cbind(
    total_instrucao_femi,
    ic_total_instrucao_femi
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
  )%>% 
  mutate(across(where(is.numeric), round)) %>% 
  mutate(across(where(is.numeric), ~ round(.x, decimais_prop)))

tab_total_instrucao_femi


## proporção -----

prop_instrucao_femi <-
  svymean(
    x = ~ VD3004, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & V2007 == "Feminino"
    ),
    na.rm = TRUE
  )


ic_prop_instrucao_femi <- 
  confint(
    object = prop_instrucao_femi,
    level = nivel_confianca
  )


prop_instrucao_femi <- as.data.frame(prop_instrucao_femi)

tab_prop_instrucao_femi <- 
  cbind(
    prop_instrucao_femi,
    ic_prop_instrucao_femi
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
  ) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

tab_prop_instrucao_femi



# 8) Idade ----------------------------------------------------------------

idade_media_femi <-
  svymean(
    x = ~ V2009, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & 
        V2007 == "Feminino"
    ),
    na.rm = TRUE
  )

ic_idade_media_femi <- 
  confint(
    object = idade_media_femi,
    level = nivel_confianca
  )

idade_media_femi
ic_idade_media_femi

idade_media_femi <- as.data.frame(idade_media_femi)

tab_idade_media_femi <- 
  cbind(
    idade_media_femi,
    ic_idade_media_femi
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
tab_total_CNAE_femi
tab_prop_CNAE_femi

tab_total_segmento_femi
tab_prop_segmento_femi

tab_rendimento_femi

tab_total_formalidade_femi
tab_prop_formalidade_femi

#tab_total_sexo_femi
#tab_prop_sexo_femi

tab_total_raca_femi
tab_prop_raca_femi

tab_total_posicao_femi
tab_prop_posicao_femi

tab_total_instrucao_femi
tab_prop_instrucao_femi

tab_idade_media_femi

# SAÍDA -------------------------------------------------------------------
library(openxlsx)

wb_femi <- createWorkbook()

# Lista com nomes das tabelas
tabelas_femi <- c(
  "tab_total_CNAE_femi",
  "tab_prop_CNAE_femi",
  "tab_total_segmento_femi", "tab_prop_segmento_femi",
  "tab_rendimento_femi",
  "tab_total_formalidade_femi", "tab_prop_formalidade_femi",
  #"tab_total_sexo_femi", "tab_prop_sexo_femi",
  "tab_total_raca_femi", "tab_prop_raca_femi",
  "tab_total_posicao_femi", "tab_prop_posicao_femi",
  "tab_total_instrucao_femi", "tab_prop_instrucao_femi",
  "tab_idade_media_femi")

# Adicionar cada tabela como uma aba
for(tab in tabelas_femi){
  addWorksheet(wb_femi, sheetName = tab)    # nome da aba = nome da tabela
  writeData(wb_femi, sheet = tab, get(tab)) # escreve o data.frame
}

caminho_femi <- "2025/significancia_novas_analises/z-saidas-tabelas/significancia_femi.xlsx"

# Salvar arquivo Excel
saveWorkbook(wb_femi, file = caminho_femi , overwrite = TRUE)



