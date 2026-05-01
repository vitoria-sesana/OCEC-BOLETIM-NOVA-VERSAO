
# segmentos ---------------------------------------------------------------

dado = dado[, seg_ativ := data.table::fcase(
  CAT_SEGMENTO_ATIV %in% c("Design",
                           "Publicidade"), 
  "Criações funcionais",
  CAT_SEGMENTO_ATIV %in% c("Teatro",
                           "Artesanato",
                           "Música",
                           "Festas e celebrações"),
  "Cultura",
  CAT_SEGMENTO_ATIV %in% c("Gastronomia"),
  "Gastronomia",
  CAT_SEGMENTO_ATIV %in% c("TIC",
                           "P&D"),
  "Tecnologia",
  CAT_SEGMENTO_ATIV %in% c("Patrimônio e Artes",
                           "Audiovisual",
                           "Editorial"),
  "Demais atividades*",
  CAT_SEGMENTO_ATIV == "","",
  default = ""
)]

# cor/raça ----------------------------------------------------------------

# amarelo, indigena e ignorado = demais raças
dado[, CAT_COR_RACA_2 := data.table::fifelse(
  CAT_COR_RACA %in% c(
    "Amarela",
    "Indígena",
    "Ignorado"
  ),
  "Demais cores/raças*", CAT_COR_RACA
)]


# preta e pardo = negros
dado[, CAT_COR_RACA_3 := data.table::fifelse(
  CAT_COR_RACA_2 %in% c(
    "Parda ",
    "Preta"
  ),
  "Negros", CAT_COR_RACA_2
)]



# nível de instrução ------------------------------------------------------

# dado[, 
#    CAT_INSTRUCAO_2 := 
#      stringr::str_replace(CAT_INSTRUCAO, " ", "\n")]
# 
# 
# ordem_desejada <- c("Sem\ninstrução", 
#                     "Fundamental\nIncompleto",
#                     "Fundamental\nCompleto",
#                     "Médio\nIncompleto",
#                     "Médio\nCompleto",  
#                     "Superior\nIncompleto",  
#                     "Superior\nCompleto")

ordem_desejada <- c("Sem instrução", 
                    "Fundamental Incompleto",
                    "Fundamental Completo",
                    "Médio Incompleto",
                    "Médio Completo",  
                    "Superior Incompleto",  
                    "Superior Completo")

dado[,
     CAT_INSTRUCAO_2 := factor(CAT_INSTRUCAO,
                               levels = ordem_desejada)
     ]



# posição na ocupação -----------------------------------------------------

dado[, CAT_POSICAO_OCUPACAO_2 := data.table::fifelse(
  CAT_POSICAO_OCUPACAO %in% c(
    "Trabalhador familiar auxiliar",
    "Empregado no setor público"
  ),
  "Demais posições*", CAT_POSICAO_OCUPACAO
)]


# faixa etária ------------------------------------------------------------

dado[, CAT_FX_ETARIA_2 := data.table::fcase(
  CAT_FX_ETARIA %in% c("14 Anos",
                       "15 a 17 Anos",
                       "18 a 24 Anos",
                       "25 a 29 Anos"), 
  "Jovens",
  CAT_FX_ETARIA %in% c("30 a 39 Anos", 
                       "40 a 49 Anos", 
                       "50 a 64 Anos"), 
  "Adultos",
  CAT_FX_ETARIA %in% c("65 Anos ou mais"), 
  "Idosos",
  default = ""
)]

ordem_desejada <- c("Jovens",
                    "Adultos",
                    "Idosos") 

dado[,
     CAT_FX_ETARIA_2 := factor(CAT_FX_ETARIA_2,
                             levels = ordem_desejada)
     ]

ordem_desejada <- c("14 Anos",
                    "15 a 17 Anos",
                    "18 a 24 Anos",
                    "25 a 29 Anos",
                    "30 a 39 Anos", 
                    "40 a 49 Anos", 
                    "50 a 64 Anos",
                    "65 Anos ou mais") 
                  
dado[,
     CAT_FX_ETARIA := factor(CAT_FX_ETARIA,
                               levels = ordem_desejada)
]


# saída -------------------------------------------------------------------

arrow::write_parquet(dado, "2025/nova_analise_2025/z-bases/dados_ijsn_tratados.parquet")

