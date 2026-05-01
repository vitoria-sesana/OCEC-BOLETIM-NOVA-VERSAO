


# CNAE --------------------------------------------------------------------

## total ----
total_CNAE_tec <-
  svytotal(
    x = ~ CNAE, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Tecnologia"
    ),
    na.rm = TRUE
  )

ic_total_CNAE_tec <- 
  confint(
    object = total_CNAE_tec,
    level = nivel_confianca
  )

total_CNAE_tec
ic_total_CNAE_tec

total_CNAE_tec <- as.data.frame(total_CNAE_tec)

tab_total_CNAE_tec <- 
  cbind(
    total_CNAE_tec,
    ic_total_CNAE_tec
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
prop_CNAE_tec <-
  svymean(
    x = ~ CNAE, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Tecnologia"
    ),
    na.rm = TRUE
  )

ic_prop_CNAE_tec <- 
  confint(
    object = prop_CNAE_tec,
    level = nivel_confianca
  )

prop_CNAE_tec
ic_prop_CNAE_tec

prop_CNAE_tec <- as.data.frame(prop_CNAE_tec)

tab_prop_CNAE_tec <- 
  cbind(
    prop_CNAE_tec,
    ic_prop_CNAE_tec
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
media_rendimento_tec <-
  svymean(
    x = ~ VD4016, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" &
        Segmento_Criativo_Agrupado == "Tecnologia"
    ),
    na.rm = TRUE
  )

ic_media_rendimento_tec <- 
  confint(
    object = media_rendimento_tec,
    level = nivel_confianca
  )

media_rendimento_tec
ic_media_rendimento_tec

media_rendimento_tec <- as.data.frame(media_rendimento_tec)

tab_rendimento_tec <- 
  cbind(
    media_rendimento_tec,
    ic_media_rendimento_tec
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
total_formalidade_tec <-
  svytotal(
    x = ~ formalidade, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Tecnologia"
    ),
    na.rm = TRUE
  )

ic_total_formalidade_tec <- 
  confint(
    object = total_formalidade_tec,
    level = nivel_confianca
  )

total_formalidade_tec
ic_total_formalidade_tec

total_formalidade_tec <- as.data.frame(total_formalidade_tec)

tab_total_formalidade_tec <- 
  cbind(
    total_formalidade_tec,
    ic_total_formalidade_tec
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
prop_formalidade_tec <-
  svymean(
    x = ~ formalidade, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Tecnologia"
    ),
    na.rm = TRUE
  )

ic_prop_formalidade_tec <- 
  confint(
    object = prop_formalidade_tec,
    level = nivel_confianca
  )

prop_formalidade_tec
ic_prop_formalidade_tec

prop_formalidade_tec <- as.data.frame(prop_formalidade_tec)

tab_prop_formalidade_tec <- 
  cbind(
    prop_formalidade_tec,
    ic_prop_formalidade_tec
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

# prop_formalidade_tec_Teste <-
#   svymean(
#     ~factor(formalidade),
#     design = subset(
#       base_design_anual,
#       VD4002 == "1" & Segmento_Criativo_Agrupado == "Tecnologia" &
#         ocupacao_criativo == "Criativo"
#     ),
#     na.rm = TRUE
#   )
# prop_formalidade_tec_Teste
# 
# contraste <- svycontrast(
#   prop_formalidade_tec_Teste,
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

total_sexo_tec <- 
  svytotal(
    ~V2007,
    design = subset(
      base_design_anual, 
      VD4002 == "1" & Segmento_Criativo_Agrupado == "Tecnologia" & 
        ocupacao_criativo == "Criativo" 
    ),
    na.rm = TRUE
  )

ic_total_sexo_tec <-
  confint(
    object = total_sexo_tec, 
    level = nivel_confianca
  )

total_sexo_tec
ic_total_sexo_tec

total_sexo_tec <- as.data.frame(total_sexo_tec)

tab_total_sexo_tec <- 
  cbind(
    total_sexo_tec,
    ic_total_sexo_tec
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

prop_sexo_tec <- 
  svymean(
    ~V2007,
    design = subset(
      base_design_anual, 
      VD4002 == "1" & Segmento_Criativo_Agrupado == "Tecnologia" & 
        ocupacao_criativo == "Criativo" 
    ),
    na.rm = TRUE
  )

ic_prop_sexo_tec <-
  confint(
    object = prop_sexo_tec, 
    level = nivel_confianca
  )


prop_sexo_tec
ic_prop_sexo_tec

prop_sexo_tec <- as.data.frame(prop_sexo_tec)

tab_prop_sexo_tec <- 
  cbind(
    prop_sexo_tec,
    ic_prop_sexo_tec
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

# prop_sexo_tec_teste <-
#   svymean(
#     ~factor(V2007),
#     design = subset(
#       base_design_anual,
#       VD4002 == "1" & Segmento_Criativo_Agrupado == "Tecnologia" &
#         ocupacao_criativo == "Criativo"
#     ),
#     na.rm = TRUE
#   )
# prop_sexo_tec_teste
# 
# contraste <- svycontrast(
#   prop_sexo_tec_teste,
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

total_raca_tec <-
  svytotal(
    x = ~ V2010_agrupada, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Tecnologia"
    ),
    na.rm = TRUE
  )

ic_total_raca_tec <- 
  confint(
    object = total_raca_tec,
    level = nivel_confianca
  )

total_raca_tec
ic_total_raca_tec

total_raca_tec <- as.data.frame(total_raca_tec)

tab_total_raca_tec <- 
  cbind(
    total_raca_tec,
    ic_total_raca_tec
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

tab_total_raca_tec 

## proporção ----

prop_raca_tec <-
  svymean(
    x = ~ V2010_agrupada, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Tecnologia"
    ),
    na.rm = TRUE
  )

ic_prop_raca_tec <- 
  confint(
    object = prop_raca_tec,
    level = nivel_confianca
  )

prop_raca_tec
ic_prop_raca_tec

prop_raca_tec <- as.data.frame(prop_raca_tec)

tab_prop_raca_tec <- 
  cbind(
    prop_raca_tec,
    ic_prop_raca_tec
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

tab_prop_raca_tec 

# 6) Posição na ocupação --------------------------------------------------

## total ---------

total_posicao_tec <-
  svytotal(
    x = ~ VD4008, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Tecnologia"
    ),
    na.rm = TRUE
  )


ic_total_posicao_tec <- 
  confint(
    object = total_posicao_tec,
    level = nivel_confianca
  )

total_posicao_tec
ic_total_posicao_tec

total_posicao_tec <- as.data.frame(total_posicao_tec)

tab_total_posicao_tec <- 
  cbind(
    total_posicao_tec,
    ic_total_posicao_tec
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

tab_total_posicao_tec

## proporção ---------

prop_posicao_tec <-
  svymean(
    x = ~ VD4008, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Tecnologia"
    ),
    na.rm = TRUE
  )


ic_prop_posicao_tec <- 
  confint(
    object = prop_posicao_tec,
    level = nivel_confianca
  )


prop_posicao_tec <- as.data.frame(prop_posicao_tec)

tab_prop_posicao_tec <- 
  cbind(
    prop_posicao_tec,
    ic_prop_posicao_tec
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

tab_prop_posicao_tec

# 7) Nível de instrução ---------------------------------------------------

## total ----

total_instrucao_tec <-
  svytotal(
    x = ~ VD3004, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Tecnologia"
    ),
    na.rm = TRUE
  )


ic_total_instrucao_tec <- 
  confint(
    object = total_instrucao_tec,
    level = nivel_confianca
  )


total_instrucao_tec <- as.data.frame(total_instrucao_tec)

tab_total_instrucao_tec <- 
  cbind(
    total_instrucao_tec,
    ic_total_instrucao_tec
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

tab_total_instrucao_tec


## proporção -----

prop_instrucao_tec <-
  svymean(
    x = ~ VD3004, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & Segmento_Criativo_Agrupado == "Tecnologia"
    ),
    na.rm = TRUE
  )


ic_prop_instrucao_tec <- 
  confint(
    object = prop_instrucao_tec,
    level = nivel_confianca
  )


prop_instrucao_tec <- as.data.frame(prop_instrucao_tec)

tab_prop_instrucao_tec <- 
  cbind(
    prop_instrucao_tec,
    ic_prop_instrucao_tec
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

tab_prop_instrucao_tec



# 8) Idade ----------------------------------------------------------------

idade_media_tec <-
  svymean(
    x = ~ V2009, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" & 
        Segmento_Criativo_Agrupado == "Tecnologia"
    ),
    na.rm = TRUE
  )

ic_idade_media_tec <- 
  confint(
    object = idade_media_tec,
    level = nivel_confianca
  )

idade_media_tec
ic_idade_media_tec

idade_media_tec <- as.data.frame(idade_media_tec)

tab_idade_media_tec <- 
  cbind(
    idade_media_tec,
    ic_idade_media_tec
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

tab_total_CNAE_tec
tab_prop_CNAE_tec

tab_rendimento_tec

tab_total_formalidade_tec
tab_prop_formalidade_tec

tab_total_sexo_tec
tab_prop_sexo_tec

tab_total_raca_tec
tab_prop_raca_tec

tab_total_posicao_tec
tab_prop_posicao_tec

tab_total_instrucao_tec
tab_prop_instrucao_tec

tab_idade_media_tec

# SAÍDA -------------------------------------------------------------------
library(openxlsx)

wb_tec <- createWorkbook()

# Lista com nomes das tabelas
tabelas_tec <- c(
  "tab_total_CNAE_tec", "tab_prop_CNAE_tec",
  "tab_rendimento_tec",
  "tab_total_formalidade_tec", "tab_prop_formalidade_tec",
  "tab_total_sexo_tec", "tab_prop_sexo_tec",
  "tab_total_raca_tec", "tab_prop_raca_tec",
  "tab_total_posicao_tec", "tab_prop_posicao_tec",
  "tab_total_instrucao_tec", "tab_prop_instrucao_tec",
  "tab_idade_media_tec")

# Adicionar cada tabela como uma aba
for(tab in tabelas_tec){
  addWorksheet(wb_tec, sheetName = tab)    # nome da aba = nome da tabela
  writeData(wb_tec, sheet = tab, get(tab)) # escreve o data.frame
}

caminho_tec <- "2025/significancia_novas_analises/z-saidas-tabelas/significancia_tec.xlsx"

# Salvar arquivo Excel
saveWorkbook(wb_tec, file = caminho_tec , overwrite = TRUE)



