# Informações do perfil do setor criativo no ES comparado aos Brasil e região Sudeste
# quais informações são relevantes

dt_geral <- dado[
  CAT_CONDICAO_OCUPACAO == "Ocupados" &
    CAT_ATIV_CRIATIVA == "Criativo"
  ]

dt_geral_criativos_2025 <- dado[
  CAT_CONDICAO_OCUPACAO == "Ocupados" &
    CAT_ATIV_CRIATIVA == "Criativo" &
    CAT_ANO == 2025  
]

# Ocupados ES SU E BR -----------------------------------------------------

## série temporal ------
dt_geral_serie_temporal <- 
  dt_geral[ QTD_OCUPADOS_NUM_1_3 > 0,
               .(Total=sum(QTD_OCUPADOS_NUM_1_3),
                 Total_Criativos=sum(fifelse(CAT_ATIV_CRIATIVA=="Criativo",
                                             QTD_OCUPADOS_NUM_1_3,0))),
  by=c("CAT_ANO","CAT_LOCAL")]

dt_geral_serie_temporal[, Total_Criativos:= round(Total_Criativos, decimais)]

dt_geral_serie_temporal


# Rendimentos ES/SU/BR -------------------------------------------------------

# geral
dt_rend_comp_geral <- 
  dado[
    CAT_CONDICAO_OCUPACAO == "Ocupados" &
      CAT_ATIV_CRIATIVA == "Criativo" &
      CAT_ANO == 2025  
    ,
  .(REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10)), # QTD_OCUPADOS_NUM_1_3
  by = c("CAT_ANO", "CAT_LOCAL", "CAT_ATIV_CRIATIVA")
  ][ order(CAT_LOCAL, CAT_ATIV_CRIATIVA, CAT_ANO) ]

dt_rend_comp_geral

# segmentos
# dt_rend_comp_segmentos <-
  dt_geral_criativos_2025[
    CAT_LOCAL == "Espírito Santo"
    ,
    .(REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_OCUPADOS_NUM_1_3)),
    by = c("CAT_ATIV_CRIATIVA", "seg_ativ")
  ][ order(-REND_HAB_REAL) ]


# gap feminino e masculino
dt_geral_por_sexo <-
  dt_geral_criativos_2025[
    ,
    .(REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10)),
    by = c("CAT_ANO", "CAT_LOCAL", "CAT_SEXO", "CAT_ATIV_CRIATIVA")
  ][ order(CAT_LOCAL, CAT_ATIV_CRIATIVA, CAT_ANO) ]

dt_geral_por_sexo


gap_rend_geral_femi <- 
  dt_geral_por_sexo[
    ,  
    .(dif = REND_HAB_REAL[CAT_SEXO == "Masculino"] - REND_HAB_REAL[CAT_SEXO == "Feminino"]),
    by = c("CAT_ANO", "CAT_LOCAL")
  ]

gap_rend_geral_femi

# gastronomia 
dt_rend_comp_gastronomia <-
  dt_geral_criativos_2025[
    seg_ativ == "Gastronomia"
    ,
    .(REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10)),
    by = c("CAT_ANO", "CAT_LOCAL", "CAT_ATIV_CRIATIVA")
  ][ order(CAT_LOCAL, CAT_ATIV_CRIATIVA, CAT_ANO) ]

# tencnologia 
dt_rend_comp_tec <-
  dt_geral_criativos_2025[
    seg_ativ == "Tecnologia"
    ,
    .(REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10)),
    by = c("CAT_ANO", "CAT_LOCAL", "CAT_ATIV_CRIATIVA")
  ][ order(CAT_LOCAL, CAT_ATIV_CRIATIVA, CAT_ANO) ]

# cultura
dt_rend_comp_cultura <-
  dt_geral_criativos_2025[
    seg_ativ == "Cultura"
    ,
    .(REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10)),
    by = c("CAT_ANO", "CAT_LOCAL", "CAT_ATIV_CRIATIVA")
  ][ order(CAT_LOCAL, CAT_ATIV_CRIATIVA, CAT_ANO) ]

# mulheres
dt_rend_comp_mulheres <-
  dt_geral_criativos_2025[
    CAT_SEXO == "Feminino" 
    ,
    .(REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10)),
    by = c("CAT_ANO", "CAT_LOCAL", "CAT_ATIV_CRIATIVA")
  ][ order(CAT_LOCAL, CAT_ATIV_CRIATIVA, CAT_ANO) ]

# negros
dt_rend_comp_raca <-
  dt_geral_criativos_2025[
    CAT_COR_RACA  %in% c("Preta", "Parda ") 
    ,
    .(REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10)),
    by = c("CAT_ANO", "CAT_LOCAL", "CAT_ATIV_CRIATIVA")
  ][ order(CAT_LOCAL, CAT_ATIV_CRIATIVA, CAT_ANO) ]



# Análises ----------------------------------------------------------------

dt_rend_comp_geral
dt_rend_comp_gastronomia
dt_rend_comp_tec
dt_rend_comp_cultura
dt_rend_comp_mulheres
dt_rend_comp_raca

gap_rend_geral_femi
