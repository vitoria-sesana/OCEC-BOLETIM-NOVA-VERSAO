# V2009

idade_media_ES <-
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
  ) 
