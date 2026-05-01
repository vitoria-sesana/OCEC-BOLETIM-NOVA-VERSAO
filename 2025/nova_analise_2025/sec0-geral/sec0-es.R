# Informações do perfil do setor criativo no ES

dt_es <- dado[
  CAT_LOCAL == "Espírito Santo" &
    CAT_ATIV_CRIATIVA == "Criativo" &
    CAT_ANO == 2025  
]

# Ocupados ES SU E BR -----------------------------------------------------

## série temporal ------
dt_es_serie_temporal <- dado[
  CAT_LOCAL == "Espírito Santo" & 
    CAT_ATIV_CRIATIVA == "Criativo" &
  QTD_OCUPADOS_NUM_1_3>0,
  .(Total=sum(QTD_OCUPADOS_NUM_1_3),
    Total_Criativos=sum(fifelse(CAT_ATIV_CRIATIVA=="Criativo",
                                QTD_OCUPADOS_NUM_1_3,0))),
  by=c("CAT_ANO","CAT_LOCAL")]

dt_es_serie_temporal[, Total_Criativos:= round(Total_Criativos, decimais_total)]

dt_es_serie_temporal <- 
  dt_es_serie_temporal %>% 
  mutate(across(where(is.numeric), ~ round(.x, decimais_total)))

# ocupados ----------------------------------------------------------------

dt_es_ocupadas <- 
  dt_es[,
              .(
                soma_amostras = sum(QTD_AMOSTRAS),
                soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
              )
  ]

dt_es_ocupadas[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais_prop)]
dt_es_ocupadas[, percent_acum := cumsum(percent)]
dt_es_ocupadas <- 
  dt_es_ocupadas %>% 
  mutate(across(where(is.numeric), ~ round(.x, decimais_total)))

# Ocupados segmentos ------------------------------------------------------

dt_es_segmentos <- 
  dt_es[seg_ativ != "", 
           .(soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3),
             soma_amostras = sum(QTD_AMOSTRAS)), 
           by = seg_ativ]

dt_es_segmentos[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais_prop)]
dt_es_segmentos[, label := paste0(seg_ativ, " ",percent, "%")]
dt_es_segmentos

# Renda --------------------------------------------------------------------
# rendimento médio criativo e não criativo

dt_es_renda <- 
  dt_es[, .(
    REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10),
    QTD_PESSOAS = sum(QTD_OCUPADOS_NUM_1_3),
    QTD_AMOSTRAS = sum(QTD_AMOSTRAS))][order(-REND_HAB_REAL)]


dt_es_renda[, monetario := paste("R$",
                                       format(round(REND_HAB_REAL, decimais_prop),
                                              big.mark = ".", 
                                              decimal.mark = ",",
                                              nsmall = decimais_prop))]


dt_es_renda

# formalidade -------------------------------------------------------------

dt_es_formalidade <- 
  dt_es[, .(
    soma_amostras = sum(QTD_AMOSTRAS),
    soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
  ),
  by = CAT_TRAB_FORMAL
  ]

dt_es_formalidade[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais_prop)]
dt_es_formalidade[, percent_acum := cumsum(percent)]
dt_es_formalidade


# Sexo --------------------------------------------------------------------

dt_es_sexo <- 
  dt_es[, .( 
    soma_amostras = sum(QTD_AMOSTRAS),
    soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
  ), 
  by = CAT_SEXO
  ]

dt_es_sexo[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais_prop)]
dt_es_sexo[, percent_acum := cumsum(percent)]
dt_es_sexo

# raça --------------------------------------------------------------------

dt_es_raca <- 
  dt_es[, .(
    soma_amostras = sum(QTD_AMOSTRAS),
    soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
  ),
  by = CAT_COR_RACA_2 # CAT_COR_RACA
  ]

dt_es_raca[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais_prop)]
dt_es_raca[, percent_acum := cumsum(percent)]
dt_es_raca


# posição na ocupação -----------------------------------------------------

dt_es_posicao <- 
  dt_es[, .(
    soma_amostras = sum(QTD_AMOSTRAS),
    soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
  ),
  by = CAT_POSICAO_OCUPACAO_2 # CAT_POSICAO_OCUPACAO
  ]

dt_es_posicao[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais_prop)]
dt_es_posicao[, percent_acum := cumsum(percent)]
dt_es_posicao


# nível de instrução ------------------------------------------------------

dt_es_instrucao <- 
  dt_es[, .(
    soma_amostras = sum(QTD_AMOSTRAS),
    soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
  ),
  by = CAT_INSTRUCAO_2
  ]

dt_es_instrucao <- dt_es_instrucao[order(CAT_INSTRUCAO_2)]
dt_es_instrucao[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais_prop)]
dt_es_instrucao[, percent_acum := cumsum(percent)]


# faixa etária ------------------------------------------------------------

dt_es_fx_etaria <- 
  dt_es[, .(
    soma_amostras = sum(QTD_AMOSTRAS),
    soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
  ),
  by = CAT_FX_ETARIA # CAT_FX_ETARIA_2
  ]

dt_es_fx_etaria <- dt_es_fx_etaria[order(CAT_FX_ETARIA)]
dt_es_fx_etaria[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais_prop)]
dt_es_fx_etaria[, percent_acum := cumsum(percent)]



# análises ----------------------------------------------------------------

dt_es_ocupadas
dt_es_serie_temporal
dt_es_segmentos
dt_es_renda
dt_es_formalidade

dt_es_sexo
dt_es_raca
dt_es_posicao
dt_es_instrucao

dt_es_fx_etaria

