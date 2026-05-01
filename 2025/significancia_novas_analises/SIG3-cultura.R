


# CNAE --------------------------------------------------------------------

## total ----
total_CNAE_cult <-
  svytotal(
    x = ~ CNAE, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Cultura"
    ),
    na.rm = TRUE
  )

ic_total_CNAE_cult <- 
  confint(
    object = total_CNAE_cult,
    level = nivel_confianca
  )

total_CNAE_cult
ic_total_CNAE_cult

total_CNAE_cult <- as.data.frame(total_CNAE_cult)

tab_total_CNAE_cult <- 
  cbind(
    total_CNAE_cult,
    ic_total_CNAE_cult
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
prop_CNAE_cult <-
  svymean(
    x = ~ CNAE, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Cultura"
    ),
    na.rm = TRUE
  )

ic_prop_CNAE_cult <- 
  confint(
    object = prop_CNAE_cult,
    level = nivel_confianca
  )

prop_CNAE_cult
ic_prop_CNAE_cult

prop_CNAE_cult <- as.data.frame(prop_CNAE_cult)

tab_prop_CNAE_cult <- 
  cbind(
    prop_CNAE_cult,
    ic_prop_CNAE_cult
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



#3) Renda geral-------------------------------------------------------------------

## média -----
media_rendimento_cult <-
  svymean(
    x = ~ VD4016, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" &
        Segmento_Criativo_Agrupado == "Cultura"
    ),
    na.rm = TRUE
  )

ic_media_rendimento_cult <- 
  confint(
    object = media_rendimento_cult,
    level = nivel_confianca
  )

media_rendimento_cult
ic_media_rendimento_cult

media_rendimento_cult <- as.data.frame(media_rendimento_cult)

tab_rendimento_cult <- 
  cbind(
    media_rendimento_cult,
    ic_media_rendimento_cult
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


#4) Formalidade -------------------------------------------------------------

## total ----
total_formalidade_cult <-
  svytotal(
    x = ~ formalidade, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Cultura"
    ),
    na.rm = TRUE
  )

ic_total_formalidade_cult <- 
  confint(
    object = total_formalidade_cult,
    level = nivel_confianca
  )

total_formalidade_cult
ic_total_formalidade_cult

total_formalidade_cult <- as.data.frame(total_formalidade_cult)

tab_total_formalidade_cult <- 
  cbind(
    total_formalidade_cult,
    ic_total_formalidade_cult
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
prop_formalidade_cult <-
  svymean(
    x = ~ formalidade, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Cultura"
    ),
    na.rm = TRUE
  )

ic_prop_formalidade_cult <- 
  confint(
    object = prop_formalidade_cult,
    level = nivel_confianca
  )

prop_formalidade_cult
ic_prop_formalidade_cult

prop_formalidade_cult <- as.data.frame(prop_formalidade_cult)

tab_prop_formalidade_cult <- 
  cbind(
    prop_formalidade_cult,
    ic_prop_formalidade_cult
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

# prop_formalidade_cult_Teste <-
#   svymean(
#     ~factor(formalidade),
#     design = subset(
#       base_design_anual,
#       VD4002 == "1" & Segmento_Criativo_Agrupado == "Cultura" &
#         ocupacao_criativo == "Criativo"
#     ),
#     na.rm = TRUE
#   )
# prop_formalidade_cult_Teste
# 
# contraste <- svycontrast(
#   prop_formalidade_cult_Teste,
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

total_sexo_cult <- 
  svytotal(
    ~V2007,
    design = subset(
      base_design_anual, 
      VD4002 == "1" & Segmento_Criativo_Agrupado == "Cultura" & 
        ocupacao_criativo == "Criativo" 
    ),
    na.rm = TRUE
  )

ic_total_sexo_cult <-
  confint(
    object = total_sexo_cult, 
    level = nivel_confianca
  )

total_sexo_cult
ic_total_sexo_cult

total_sexo_cult <- as.data.frame(total_sexo_cult)

tab_total_sexo_cult <- 
  cbind(
    total_sexo_cult,
    ic_total_sexo_cult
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

prop_sexo_cult <- 
  svymean(
    ~V2007,
    design = subset(
      base_design_anual, 
      VD4002 == "1" & Segmento_Criativo_Agrupado == "Cultura" & 
        ocupacao_criativo == "Criativo" 
    ),
    na.rm = TRUE
  )

ic_prop_sexo_cult <-
  confint(
    object = prop_sexo_cult, 
    level = nivel_confianca
  )


prop_sexo_cult
ic_prop_sexo_cult

prop_sexo_cult <- as.data.frame(prop_sexo_cult)

tab_prop_sexo_cult <- 
  cbind(
    prop_sexo_cult,
    ic_prop_sexo_cult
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
  ) %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

## teste de proporção ----

# prop_sexo_cult_teste <-
#   svymean(
#     ~factor(V2007),
#     design = subset(
#       base_design_anual,
#       VD4002 == "1" & Segmento_Criativo_Agrupado == "Cultura" &
#         ocupacao_criativo == "Criativo"
#     ),
#     na.rm = TRUE
#   )
# prop_sexo_cult_teste
# 
# contraste <- svycontrast(
#   prop_sexo_cult_teste,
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

total_raca_cult <-
  svytotal(
    x = ~ V2010_agrupada, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Cultura"
    ),
    na.rm = TRUE
  )

ic_total_raca_cult <- 
  confint(
    object = total_raca_cult,
    level = nivel_confianca
  )

total_raca_cult
ic_total_raca_cult

total_raca_cult <- as.data.frame(total_raca_cult)

tab_total_raca_cult <- 
  cbind(
    total_raca_cult,
    ic_total_raca_cult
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

tab_total_raca_cult 

## proporção ----

prop_raca_cult <-
  svymean(
    x = ~ V2010_agrupada, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Cultura"
    ),
    na.rm = TRUE
  )

ic_prop_raca_cult <- 
  confint(
    object = prop_raca_cult,
    level = nivel_confianca
  )

prop_raca_cult
ic_prop_raca_cult

prop_raca_cult <- as.data.frame(prop_raca_cult)

tab_prop_raca_cult <- 
  cbind(
    prop_raca_cult,
    ic_prop_raca_cult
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

tab_prop_raca_cult 

# 6) Posição na ocupação --------------------------------------------------

## total ---------

total_posicao_cult <-
  svytotal(
    x = ~ VD4008, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Cultura"
    ),
    na.rm = TRUE
  )


ic_total_posicao_cult <- 
  confint(
    object = total_posicao_cult,
    level = nivel_confianca
  )

total_posicao_cult
ic_total_posicao_cult

total_posicao_cult <- as.data.frame(total_posicao_cult)

tab_total_posicao_cult <- 
  cbind(
    total_posicao_cult,
    ic_total_posicao_cult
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

tab_total_posicao_cult

## proporção ---------

prop_posicao_cult <-
  svymean(
    x = ~ VD4008, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Cultura"
    ),
    na.rm = TRUE
  )


ic_prop_posicao_cult <- 
  confint(
    object = prop_posicao_cult,
    level = nivel_confianca
  )


prop_posicao_cult <- as.data.frame(prop_posicao_cult)

tab_prop_posicao_cult <- 
  cbind(
    prop_posicao_cult,
    ic_prop_posicao_cult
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

tab_prop_posicao_cult

# 7) Nível de instrução ---------------------------------------------------

## total ----

total_instrucao_cult <-
  svytotal(
    x = ~ VD3004, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Cultura"
    ),
    na.rm = TRUE
  )


ic_total_instrucao_cult <- 
  confint(
    object = total_instrucao_cult,
    level = nivel_confianca
  )


total_instrucao_cult <- as.data.frame(total_instrucao_cult)

tab_total_instrucao_cult <- 
  cbind(
    total_instrucao_cult,
    ic_total_instrucao_cult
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

tab_total_instrucao_cult


## proporção -----

prop_instrucao_cult <-
  svymean(
    x = ~ VD3004, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Cultura"
    ),
    na.rm = TRUE
  )


ic_prop_instrucao_cult <- 
  confint(
    object = prop_instrucao_cult,
    level = nivel_confianca
  )


prop_instrucao_cult <- as.data.frame(prop_instrucao_cult)

tab_prop_instrucao_cult <- 
  cbind(
    prop_instrucao_cult,
    ic_prop_instrucao_cult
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

tab_prop_instrucao_cult



# 8) Idade ----------------------------------------------------------------

idade_media_cult <-
  svymean(
    x = ~ V2009, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & 
        Segmento_Criativo_Agrupado == "Cultura"
    ),
    na.rm = TRUE
  )

ic_idade_media_cult <- 
  confint(
    object = idade_media_cult,
    level = nivel_confianca
  )

idade_media_cult
ic_idade_media_cult

idade_media_cult <- as.data.frame(idade_media_cult)

tab_idade_media_cult <- 
  cbind(
    idade_media_cult,
    ic_idade_media_cult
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
tab_total_CNAE_cult
tab_prop_CNAE_cult

tab_rendimento_cult

tab_total_formalidade_cult
tab_prop_formalidade_cult

tab_total_sexo_cult
tab_prop_sexo_cult

tab_total_raca_cult
tab_prop_raca_cult

tab_total_posicao_cult
tab_prop_posicao_cult

tab_total_instrucao_cult
tab_prop_instrucao_cult

tab_idade_media_cult

# SAÍDA -------------------------------------------------------------------
library(openxlsx)

wb_cult <- createWorkbook()

# Lista com nomes das tabelas
tabelas_cult <- c(
  "tab_total_CNAE_cult", "tab_prop_CNAE_cult",
  "tab_rendimento_cult",
  "tab_total_formalidade_cult", "tab_prop_formalidade_cult",
  "tab_total_sexo_cult", "tab_prop_sexo_cult",
  "tab_total_raca_cult", "tab_prop_raca_cult",
  "tab_total_posicao_cult", "tab_prop_posicao_cult",
  "tab_total_instrucao_cult", "tab_prop_instrucao_cult",
  "tab_idade_media_cult")

# Adicionar cada tabela como uma aba
for(tab in tabelas_cult){
  addWorksheet(wb_cult, sheetName = tab)    # nome da aba = nome da tabela
  writeData(wb_cult, sheet = tab, get(tab)) # escreve o data.frame
}

caminho_cult <- "2025/significancia_novas_analises/z-saidas-tabelas/significancia_cult.xlsx"

# Salvar arquivo Excel
saveWorkbook(wb_cult, file = caminho_cult , overwrite = TRUE)



