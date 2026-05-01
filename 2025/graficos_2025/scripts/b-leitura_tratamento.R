# # Leitura e  tratamentoo das bases - ES, SE, BR
# # Responsável: Victor Nunes Toscano
# 
# # bibliotecas -------------------------------------------------------------
# library(data.table)
# 
# 
# # leitura -----------------------------------------------------------------
# arquivos <- list.files("~/FS/NAGI/Rotinas/Dados_Relatorios/Bases/IJSN/EconomiaCriativa/", 
#                        full.names = T, pattern = "*.parquet")
# 
# dados <- data.table()
# 
# for (i in 1:length(arquivos)) {
#   dado <- arrow::read_parquet(arquivos[i])
# 
#   dado <- dado[CAT_LOCAL %in% c("Espírito Santo",
#                                 "Sudeste",
#                                 "Brasil"),]
#   dados <- rbind(dados,dado)
# }
# 
# 
# # saída -------------------------------------------------------------------
# arrow::write_parquet(dados,"~/FS/NAGI/Rotinas/Dados_Relatorios/Bases/IJSN/EconomiaCriativa/serie_temp_ES_SE_BR.parquet")
