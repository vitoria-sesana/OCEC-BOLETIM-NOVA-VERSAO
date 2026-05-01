# tabelas das taxas de informalidades e formalidade 
# demanda karina 22/01/2025

# gráfico 18 --------------------------------------------------------------

dado[, CAT_SEG_ATIV_AGRUP := fcase(
  CAT_SEGMENTO_ATIV %in% c(
    "Design",
    "Publicidade"
  ), "Criações funcionais",
  CAT_SEGMENTO_ATIV %in% c(
    "Teatro",
    "Artesanato",
    "Música",
    "Festas e celebrações"
  ), "Cultura",
  CAT_SEGMENTO_ATIV %in% c("Gastronomia"), "Gastronomia",
  CAT_SEGMENTO_ATIV %in% c(
    "TIC",
    "P&D"
  ), "Tecnologia",
  CAT_SEGMENTO_ATIV %in% c("Audiovisual",
                           "Editorial"),
  "Mídia",
  CAT_SEGMENTO_ATIV %in% c("Patrimônio e Artes"),
  "Patrimônio e Artes",
  CAT_SEGMENTO_ATIV == "", "",
  default = "Demais atividades"
)]

dado <- dado[, NUM_PESSOAS_18 := data.table::fcase(
  CAT_TRAB_FORMAL %in% c(
    "Informal",
    "Formal"
  ) & CAT_SEG_ATIV_AGRUP %in% c(
    "Tecnologia",
    "Gastronomia",        
    "Mídia",  
    "Patrimônio e Artes",
    "Criações funcionais",
    "Cultura"
  ),
  QTD_PESSOAS,
  default = 0
)]

tab_18 <- dado[
  CAT_ANO == 2025 &
    CAT_ATIV_CRIATIVA == "Criativo" &
    CAT_LOCAL == "Espírito Santo",
  .(
    QTD_PESSOAS = sum(NUM_PESSOAS_18)
  ),
  by = c("CAT_SEG_ATIV_AGRUP", "CAT_TRAB_FORMAL")
]

# Calcular o total de pessoas por grupo racial
tab_18[, TOTAL_PESSOAS := sum(QTD_PESSOAS), by = CAT_SEG_ATIV_AGRUP]

# Calcular a taxa (proporção) para cada categoria
tab_18[, TAXA := round((QTD_PESSOAS / TOTAL_PESSOAS)* 100, decimais)]

# gráfico 20 --------------------------------------------------------------

dado[, CAT_COR_RACA_AGRUP := fifelse(CAT_COR_RACA %in% c(
  "Ignorado",
  "Indígena",
  "Amarela"
), "Outras", CAT_COR_RACA)]

dado$CAT_COR_RACA_AGRUP %>% unique()

dado <- dado[, NUM_PESSOAS_20 := data.table::fcase(
  CAT_TRAB_FORMAL %in% c(
    "Informal",
    "Formal"
  ) & CAT_COR_RACA_AGRUP %in% c(
    "Branca",
    "Preta",
    "Outras",
    "Parda "
  ),
  QTD_PESSOAS,
  default = 0
)]

tab_20 <- dado[
  CAT_ANO == 2025 &
    CAT_ATIV_CRIATIVA == "Criativo" &
    CAT_LOCAL == "Espírito Santo",
  .(
    QTD_PESSOAS = sum(NUM_PESSOAS_20)
  ),
  by = c("CAT_COR_RACA_AGRUP", "CAT_TRAB_FORMAL")
]

# Calcular o total de pessoas por grupo racial
tab_20[, TOTAL_PESSOAS := sum(QTD_PESSOAS), by = CAT_COR_RACA_AGRUP]

# Calcular a taxa (proporção) para cada categoria
tab_20[, TAXA := round((QTD_PESSOAS / TOTAL_PESSOAS)* 100, 2)]


# gráfico 22 --------------------------------------------------------------

dado$CAT_INSTRUCAO %>% unique()

dado <- dado[, NUM_PESSOAS_22 := data.table::fcase(
  CAT_TRAB_FORMAL %in% c(
    "Informal",
    "Formal"
  ) & CAT_INSTRUCAO %in% c(
    "Sem instrução",
    "Fundamental Incompleto",
    "Fundamental Completo",
    "Médio Incompleto",
    "Médio Completo",
    "Superior Incompleto",
    "Superior Completo"
  ),
  QTD_PESSOAS,
  default = 0
)]

tab_22 <- dado[
  CAT_ANO == 2025 &
    CAT_ATIV_CRIATIVA == "Criativo" &
    CAT_LOCAL == "Espírito Santo",
  .(
    QTD_PESSOAS = sum(NUM_PESSOAS_22)
  ),
  by = c("CAT_INSTRUCAO", "CAT_TRAB_FORMAL")
]

# Calcular o total de pessoas por grupo racial
tab_22[, TOTAL_PESSOAS := sum(QTD_PESSOAS), by = CAT_INSTRUCAO]

# Calcular a taxa (proporção) para cada categoria
tab_22[, TAXA := round((QTD_PESSOAS / TOTAL_PESSOAS)* 100, 2)]


# gráfico 23 --------------------------------------------------------------

dado[, CAT_POSICAO_OCUPACAO_AGREG := fifelse(
  CAT_POSICAO_OCUPACAO %in% c(
    "Empregado no setor público",
    "Trabalhador familiar auxiliar"
  ),
  "Demais posições",
  CAT_POSICAO_OCUPACAO
)]

dado[, NUM_PESSOAS_23 := data.table::fcase(
  CAT_TRAB_FORMAL %in% c(
    "Informal",
    "Formal"
  ) & CAT_POSICAO_OCUPACAO_AGREG %in% c(
    "Empregado no setor privado",
    "Conta-própria",
    "Empregador",
    "Demais posições",
    "Trabalhador doméstico"
  ),
  QTD_PESSOAS,
  default = 0
)]

tab_23 <- dado[
  CAT_ANO == 2025 &
    CAT_ATIV_CRIATIVA == "Criativo" &
    CAT_LOCAL == "Espírito Santo",
  .(
    # TX = 
    QTD_PESSOAS = sum(NUM_PESSOAS_23)
  ),
  by = c("CAT_POSICAO_OCUPACAO_AGREG", "CAT_TRAB_FORMAL")
]

# Calcular o total de pessoas por grupo racial
tab_23[, TOTAL_PESSOAS := sum(QTD_PESSOAS), by = CAT_POSICAO_OCUPACAO_AGREG]

# Calcular a taxa (proporção) para cada categoria
tab_23[, TAXA := round((QTD_PESSOAS / TOTAL_PESSOAS)* 100, 2)]



# saída -------------------------------------------------------------------
# 
# library(openxlsx)
# 
# wb <- createWorkbook()
# 
# addWorksheet(wb, "segmento_criativo")
# writeData(wb, "segmento_criativo", tab_18)
# 
# addWorksheet(wb, "cor_raca")
# writeData(wb, "cor_raca", tab_20)
# 
# addWorksheet(wb, "grau_de_instrucao")
# writeData(wb, "grau_de_instrucao", tab_22)
# 
# addWorksheet(wb, "posicao_ocupacao")
# writeData(wb, "posicao_ocupacao", tab_23)
# 
# # Salve o arquivo Excel
# saveWorkbook(wb, file = "saidas/taxas_formalidade.xlsx", overwrite = TRUE)

