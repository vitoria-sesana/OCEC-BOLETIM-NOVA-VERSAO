# Preparação da base para ajustar colunas e tipos de dados
# Responsável: Victor Nunes Toscano

# # biblioteca --------------------------------------------------------------
library(data.table)

# # leitura -----------------------------------------------------------------
 
# caminho <- "2025/graficos_2025/bases/Economia_criativa_Pnadc_Media_output.csv.crdownload"
# dado <- data.table::fread(file = caminho) |> 
#   setDT() 

caminho <- "2025/graficos_2025/bases/serie_temp_ES_SE_BR.parquet"
dado <- arrow::read_parquet(file = caminho) |> 
    setDT()

dado <- dado[CAT_LOCAL %in% c("Espírito Santo",
                      "Sudeste",
                      "Brasil"),
     ]

# Tratamento de números ---------------------------------------------------
# Identificando as colunas que começam com "QTD_"
colunas_qtd <- names(dado)[startsWith(names(dado), "QTD_")]

# Função para converter e substituir a vírgula por ponto
converter_para_numerico <- function(x) as.numeric(gsub(",", ".", x))

# Aplicando a função a todas as colunas identificadas
dado[, (colunas_qtd) := lapply(.SD, converter_para_numerico), .SDcols = colunas_qtd]

# Verificações ------------------------------------------------------------
# str(dado)
# summary(dado[, ..colunas_qtd])

rm(colunas_qtd,converter_para_numerico)
gc()
