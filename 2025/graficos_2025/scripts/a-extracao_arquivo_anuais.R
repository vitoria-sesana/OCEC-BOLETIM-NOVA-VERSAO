# # Extração dos arquivos anuais
# # Responsável: Victor Nunes Toscano
# 
# # bibliotecas -------------------------------------------------------------
# library(data.table)
# 
# # Mapa de arquivos --------------------------------------------------------
# 
# mapa_anos <- fread("bases/Economia_criativa_Pnadc_Media_output-001.csv",
#                    select = c("CAT_ANO"))
# mapa_anos <- mapa_anos[,.(nlinhas=.N),by=CAT_ANO]
# mapa_anos[,inicio:=cumsum(nlinhas)-nlinhas]
# fwrite(mapa_anos,"bases/mapa_anos.csv")
# 
# # arquivos auxiliares -----------------------------------------------------
# nomes <- fread("bases/nomes_vars.csv")
# # mapa_anos <- fread("bases/mapa_anos.csv")
# 
# # extração ----------------------------------------------------------------
# for (i in 1:length(mapa_anos$CAT_ANO)) {
#   dado <- fread("bases/Economia_criativa_Pnadc_Media_output-001.csv", 
#                 header = T,
#                 skip = mapa_anos$inicio[i],
#                 nrows = mapa_anos$nlinhas[i],
#                 encoding = "Latin-1")
#   names(dado) <- nomes$names_dado
#   ano <- as.character(unique(dado$CAT_ANO))
#   nome_arquivo <- paste0("~/FS/NAGI/Rotinas/Dados_Relatorios/Bases/IJSN/EconomiaCriativa/EC_",ano,".parquet")
#   arrow::write_parquet(dado,nome_arquivo)
#   gc()
# }
