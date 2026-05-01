# 3) Renda geral-------------------------------------------------------------------
  
## média -----
media_rendimento_ES <-
  svymean(
    x = ~ VD4016, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" &
        Segmento_Criativo_Agrupado_corrigido == "Demais"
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

tab_rendimento_ES



# x[ ----------------------------------------------------------------------


media_rend_segmentos <-
  svyby(
    formula = ~VD4016, 
    by = ~Segmento_Criativo_Agrupado, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" 
    ),
    FUN = svymean,
    na.rm = TRUE
  )

ic_media_rend_segmentos <- 
  confint(
    object = media_rend_segmentos,
    level = nivel_confianca
  )

tab_media_rend_segmentos <- 
  cbind(
    media_rend_segmentos,
    ic_media_rend_segmentos
  ) %>%
  as.data.frame() %>%  
  rename(
    "Categoria" = "Segmento_Criativo_Agrupado",
    "Rendimento médio" = "VD4016",
    "Erro padrão" = "se",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  )  %>% 
  mutate(
    dif = `Limite superior` - `Limite inferior`
  )

tab_media_rend_segmentos

# SEM AGRUPAMENTO ---------------------------------------------------------


media_rend_segmentos_corrigido <-
  svyby(
    formula = ~VD4016, 
    by = ~Segmento_Criativo_Agrupado_corrigido, 
    design = subset(
      base_design_anual,
      ocupacao_criativo == "Criativo" &
        VD4002 == "1" 
    ),
    FUN = svymean,
    na.rm = TRUE
  )

ic_media_rend_segmentos_corrigido <- 
  confint(
    object = media_rend_segmentos_corrigido,
    level = nivel_confianca
  )

tab_media_rend_segmentos_corrigido <- 
  cbind(
    media_rend_segmentos_corrigido,
    ic_media_rend_segmentos_corrigido
  ) %>%
  as.data.frame() %>%  
  rename(
    "Categoria" = "Segmento_Criativo_Agrupado_corrigido",
    "Rendimento médio" = "VD4016",
    "Erro padrão" = "se",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  )  %>% 
  mutate(
    dif = `Limite superior` - `Limite inferior`
  )

tab_media_rend_segmentos_corrigido



# an0alises ----------------------------------------------------------------


tab_media_rend_segmentos %>% arrange(desc(dif))
tab_media_rend_segmentos_corrigido %>% arrange(desc(dif))
