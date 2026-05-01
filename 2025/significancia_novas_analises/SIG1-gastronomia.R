


# CNAE --------------------------------------------------------------------

## total ----
total_CNAE_gastro <-
  svytotal(
    x = ~ CNAE, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Gastronomia"
    ),
    na.rm = TRUE
  )

ic_total_CNAE_gastro <- 
  confint(
    object = total_CNAE_gastro,
    level = nivel_confianca
  )

total_CNAE_gastro
ic_total_CNAE_gastro

total_CNAE_gastro <- as.data.frame(total_CNAE_gastro)

tab_total_CNAE_gastro <- 
  cbind(
    total_CNAE_gastro,
    ic_total_CNAE_gastro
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
  mutate(across(where(is.numeric), ~ round(.x, decimais_total)))


## proporção ----
prop_CNAE_gastro <-
  svymean(
    x = ~ CNAE, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Gastronomia"
    ),
    na.rm = TRUE
  )

ic_prop_CNAE_gastro <- 
  confint(
    object = prop_CNAE_gastro,
    level = nivel_confianca
  )

prop_CNAE_gastro
ic_prop_CNAE_gastro

prop_CNAE_gastro <- as.data.frame(prop_CNAE_gastro)

tab_prop_CNAE_gastro <- 
  cbind(
    prop_CNAE_gastro,
    ic_prop_CNAE_gastro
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
media_rendimento_gastro <-
  svymean(
    x = ~ VD4016, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" &
        Segmento_Criativo_Agrupado == "Gastronomia"
    ),
    na.rm = TRUE
  )

ic_media_rendimento_gastro <- 
  confint(
    object = media_rendimento_gastro,
    level = nivel_confianca
  )

media_rendimento_gastro
ic_media_rendimento_gastro

media_rendimento_gastro <- as.data.frame(media_rendimento_gastro)

tab_rendimento_gastro <- 
  cbind(
    media_rendimento_gastro,
    ic_media_rendimento_gastro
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
total_formalidade_gastro <-
  svytotal(
    x = ~ formalidade, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Gastronomia"
    ),
    na.rm = TRUE
  )

ic_total_formalidade_gastro <- 
  confint(
    object = total_formalidade_gastro,
    level = nivel_confianca
  )

total_formalidade_gastro
ic_total_formalidade_gastro

total_formalidade_gastro <- as.data.frame(total_formalidade_gastro)

tab_total_formalidade_gastro <- 
  cbind(
    total_formalidade_gastro,
    ic_total_formalidade_gastro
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
prop_formalidade_gastro <-
  svymean(
    x = ~ formalidade, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Gastronomia"
    ),
    na.rm = TRUE
  )

ic_prop_formalidade_gastro <- 
  confint(
    object = prop_formalidade_gastro,
    level = nivel_confianca
  )

prop_formalidade_gastro
ic_prop_formalidade_gastro

prop_formalidade_gastro <- as.data.frame(prop_formalidade_gastro)

tab_prop_formalidade_gastro <- 
  cbind(
    prop_formalidade_gastro,
    ic_prop_formalidade_gastro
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

# prop_formalidade_gastro_Teste <-
#   svymean(
#     ~factor(formalidade),
#     design = subset(
#       base_design_anual,
#       VD4002 == "1" & Segmento_Criativo_Agrupado == "Gastronomia" &
#         ocupacao_criativo == "Criativo"
#     ),
#     na.rm = TRUE
#   )
# prop_formalidade_gastro_Teste
# 
# contraste <- svycontrast(
#   prop_formalidade_gastro_Teste,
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

total_sexo_gastro <- 
  svytotal(
    ~V2007,
    design = subset(
      base_design_anual, 
      VD4002 == "1" & Segmento_Criativo_Agrupado == "Gastronomia" & 
        ocupacao_criativo == "Criativo" 
    ),
    na.rm = TRUE
  )

ic_total_sexo_gastro <-
  confint(
    object = total_sexo_gastro, 
    level = nivel_confianca
  )

total_sexo_gastro
ic_total_sexo_gastro

total_sexo_gastro <- as.data.frame(total_sexo_gastro)

tab_total_sexo_gastro <- 
  cbind(
    total_sexo_gastro,
    ic_total_sexo_gastro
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
  ) %>% 
  arrange(desc(`Total`)) %>% 
  mutate(across(where(is.numeric), round)) %>% 
  mutate(across(where(is.numeric), ~ round(.x, decimais_prop)))

## proporção ----

prop_sexo_gastro <- 
  svymean(
    ~V2007,
    design = subset(
      base_design_anual, 
      VD4002 == "1" & Segmento_Criativo_Agrupado == "Gastronomia" & 
        ocupacao_criativo == "Criativo" 
    ),
    na.rm = TRUE
  )

ic_prop_sexo_gastro <-
  confint(
    object = prop_sexo_gastro, 
    level = nivel_confianca
  )


prop_sexo_gastro
ic_prop_sexo_gastro

prop_sexo_gastro <- as.data.frame(prop_sexo_gastro)

tab_prop_sexo_gastro <- 
  cbind(
    prop_sexo_gastro,
    ic_prop_sexo_gastro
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

# prop_sexo_gastro_teste <-
#   svymean(
#     ~factor(V2007),
#     design = subset(
#       base_design_anual,
#       VD4002 == "1" & Segmento_Criativo_Agrupado == "Gastronomia" &
#         ocupacao_criativo == "Criativo"
#     ),
#     na.rm = TRUE
#   )
# prop_sexo_gastro_teste
# 
# contraste <- svycontrast(
#   prop_sexo_gastro_teste,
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

total_raca_gastro <-
  svytotal(
    x = ~ V2010_agrupada, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Gastronomia"
    ),
    na.rm = TRUE
  )

ic_total_raca_gastro <- 
  confint(
    object = total_raca_gastro,
    level = nivel_confianca
  )

total_raca_gastro
ic_total_raca_gastro

total_raca_gastro <- as.data.frame(total_raca_gastro)

tab_total_raca_gastro <- 
  cbind(
    total_raca_gastro,
    ic_total_raca_gastro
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

tab_total_raca_gastro 

## proporção ----

prop_raca_gastro <-
  svymean(
    x = ~ V2010_agrupada, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Gastronomia"
    ),
    na.rm = TRUE
  )

ic_prop_raca_gastro <- 
  confint(
    object = prop_raca_gastro,
    level = nivel_confianca
  )

prop_raca_gastro
ic_prop_raca_gastro

prop_raca_gastro <- as.data.frame(prop_raca_gastro)

tab_prop_raca_gastro <- 
  cbind(
    prop_raca_gastro,
    ic_prop_raca_gastro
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

tab_prop_raca_gastro 

# 6) Posição na ocupação --------------------------------------------------

## total ---------

total_posicao_gastro <-
  svytotal(
    x = ~ VD4008, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Gastronomia"
    ),
    na.rm = TRUE
  )


ic_total_posicao_gastro <- 
  confint(
    object = total_posicao_gastro,
    level = nivel_confianca
  )

total_posicao_gastro
ic_total_posicao_gastro

total_posicao_gastro <- as.data.frame(total_posicao_gastro)

tab_total_posicao_gastro <- 
  cbind(
    total_posicao_gastro,
    ic_total_posicao_gastro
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

tab_total_posicao_gastro

## proporção ---------

prop_posicao_gastro <-
  svymean(
    x = ~ VD4008, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Gastronomia"
    ),
    na.rm = TRUE
  )


ic_prop_posicao_gastro <- 
  confint(
    object = prop_posicao_gastro,
    level = nivel_confianca
  )


prop_posicao_gastro <- as.data.frame(prop_posicao_gastro)

tab_prop_posicao_gastro <- 
  cbind(
    prop_posicao_gastro,
    ic_prop_posicao_gastro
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

tab_prop_posicao_gastro

# 7) Nível de instrução ---------------------------------------------------

## total ----

total_instrucao_gastro <-
  svytotal(
    x = ~ VD3004, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Gastronomia"
    ),
    na.rm = TRUE
  )


ic_total_instrucao_gastro <- 
  confint(
    object = total_instrucao_gastro,
    level = nivel_confianca
  )


total_instrucao_gastro <- as.data.frame(total_instrucao_gastro)

tab_total_instrucao_gastro <- 
  cbind(
    total_instrucao_gastro,
    ic_total_instrucao_gastro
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

tab_total_instrucao_gastro


## proporção -----

prop_instrucao_gastro <-
  svymean(
    x = ~ VD3004, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & 
        Segmento_Criativo_Agrupado == "Gastronomia"
    ),
    na.rm = TRUE
  )


ic_prop_instrucao_gastro <- 
  confint(
    object = prop_instrucao_gastro,
    level = nivel_confianca
  )


prop_instrucao_gastro <- as.data.frame(prop_instrucao_gastro)

tab_prop_instrucao_gastro <- 
  cbind(
    prop_instrucao_gastro,
    ic_prop_instrucao_gastro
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

tab_prop_instrucao_gastro



# 8) Idade ----------------------------------------------------------------

idade_media_gastro <-
  svymean(
    x = ~ V2009, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & 
        Segmento_Criativo_Agrupado == "Gastronomia"
    ),
    na.rm = TRUE
  )

ic_idade_media_gastro <- 
  confint(
    object = idade_media_gastro,
    level = nivel_confianca
  )

idade_media_gastro
ic_idade_media_gastro

idade_media_gastro <- as.data.frame(idade_media_gastro)

tab_idade_media_gastro <- 
  cbind(
    idade_media_gastro,
    ic_idade_media_gastro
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
tab_total_CNAE_gastro
tab_prop_CNAE_gastro

tab_rendimento_gastro

tab_total_formalidade_gastro
tab_prop_formalidade_gastro

tab_total_sexo_gastro
tab_prop_sexo_gastro

tab_total_raca_gastro
tab_prop_raca_gastro

tab_total_posicao_gastro
tab_prop_posicao_gastro

tab_total_instrucao_gastro
tab_prop_instrucao_gastro

tab_idade_media_gastro

# SAÍDA -------------------------------------------------------------------
library(openxlsx)

wb_gastro <- createWorkbook()

# Lista com nomes das tabelas
tabelas_gastro <- c(
  "tab_total_CNAE_gastro", "tab_prop_CNAE_gastro",
  "tab_rendimento_gastro",
  "tab_total_formalidade_gastro", "tab_prop_formalidade_gastro",
  "tab_total_sexo_gastro", "tab_prop_sexo_gastro",
  "tab_total_raca_gastro", "tab_prop_raca_gastro",
  "tab_total_posicao_gastro", "tab_prop_posicao_gastro",
  "tab_total_instrucao_gastro", "tab_prop_instrucao_gastro",
  "tab_idade_media_gastro")

# Adicionar cada tabela como uma aba
for(tab in tabelas_gastro){
  addWorksheet(wb_gastro, sheetName = tab)    # nome da aba = nome da tabela
  writeData(wb_gastro, sheet = tab, get(tab)) # escreve o data.frame
}

caminho_gastro <- "2025/significancia_novas_analises/z-saidas-tabelas/significancia_gastro.xlsx"

# Salvar arquivo Excel
saveWorkbook(wb_gastro, file = caminho_gastro , overwrite = TRUE)



