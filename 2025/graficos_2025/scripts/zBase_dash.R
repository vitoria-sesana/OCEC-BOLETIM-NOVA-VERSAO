library(dplyr)
library(data.table)

caminho <- "2024/graficos_2024/bases/serie_temp_ES_SE_BR.parquet"
dado <- arrow::read_parquet(file = caminho) |> 
  setDT()

dado <- dado[CAT_LOCAL %in% c("Espírito Santo",
                              "Sudeste",
                              "Brasil"),
]

colunas_qtd <- names(dado)[startsWith(names(dado), "QTD_")]
converter_para_numerico <- function(x) as.numeric(gsub(",", ".", x))
dado[, (colunas_qtd) := lapply(.SD, converter_para_numerico), .SDcols = colunas_qtd]
rm(colunas_qtd,converter_para_numerico)
gc()

dado[, seg_ativ := data.table::fcase(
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
  default = "Demais atividades*"
)]


dado[, CAT_COR_RACA_2 := data.table::fifelse(
  CAT_COR_RACA %in% c(
    "Amarela",
    "Indígena",
    "Ignorado"
  ),
  "Demais cores/raças*", CAT_COR_RACA
)]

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

dado[, CAT_POSICAO_OCUPACAO_2 := data.table::fifelse(
  CAT_POSICAO_OCUPACAO %in% c(
    "Trabalhador familiar auxiliar",
    "Empregado no setor público"
  ),
  "Demais posições*", CAT_POSICAO_OCUPACAO
)]

# dado[, NUM_PESSOAS_20 := data.table::fcase(
#   CAT_TRAB_FORMAL %in% c(
#     "Informal",
#     "Formal"
#   ),
#   QTD_PESSOAS,
#   default = 0
# )]

saida_dado <-
  dado[,
     .(seg_ativ,
       CAT_ATIV_CRIATIVA,
       CAT_ANO,
       CAT_LOCAL,
       CAT_CONDICAO_OCUPACAO,
       QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10,
       QTD_DEN_9_10,
       CAT_TRAB_FORMAL,
       QTD_PESSOAS_INFORMAL,
       CAT_SEXO,
       CAT_COR_RACA_2,
       CAT_FX_ETARIA_2,
       CAT_INSTRUCAO,
       CAT_POSICAO_OCUPACAO_2,
       QTD_AMOSTRAS,
       QTD_OCUPADOS_NUM_1_3,
       NUM_PESSOAS_20
)]

arrow::write_parquet(
  arrow::as_arrow_table(saida_dado),
  "./saidas/base_dashboaard_2024.parquet")

writexl::write_xlsx(
  saida_dado,
  "./saidas/base_dashboaard_2024.xlsx"
)
