
# ocupação ----------------------------------------------------------------

library(openxlsx)

wb <- createWorkbook()

addWorksheet(wb, "ocpd_ano_ES")
writeData(wb, "ocpd_ano_ES", r1)

addWorksheet(wb, "ocpd_ano_ES_SE_BR")
writeData(wb, "ocpd_ano_ES_SE_BR", r8)

addWorksheet(wb, "segmentos_criativos")
writeData(wb, "segmentos_criativos", r2)

addWorksheet(wb, "genero")
writeData(wb, "genero", r3)

addWorksheet(wb, "cor_raca")
writeData(wb, "cor_raca", r4)

addWorksheet(wb, "fx_etaria")
writeData(wb, "fx_etaria", r5)

addWorksheet(wb, "instrucao")
writeData(wb, "instrucao", r6)

addWorksheet(wb, "posicao_ocupacao")
writeData(wb, "posicao_ocupacao", r7)

# Salve o arquivo Excel
saveWorkbook(
  wb,
  file = "2025/graficos_2025/saidas/tabelas/tabelas_ocupacao.xlsx", 
  overwrite = TRUE)

# rendimento --------------------------------------------------------------

wc <- createWorkbook()

addWorksheet(wc, "rend_ano_ES_SE_BR")
writeData(wc, "rend_ano_ES_SE_BR", tab_v01)

addWorksheet(wc, "rend_ano_ES")
writeData(wc, "rend_ano_ES", tab_v02)

addWorksheet(wc, "segmentos_criativos")
writeData(wc, "segmentos_criativos", tab_v03)

addWorksheet(wc, "genero")
writeData(wc, "genero", tab_v04)

addWorksheet(wc, "cor_raca")
writeData(wc, "cor_raca", tab_v05)

addWorksheet(wc, "fx_etaria")
writeData(wc, "fx_etaria", tab_v06)

addWorksheet(wc, "instrucao")
writeData(wc, "instrucao", tab_v07)

addWorksheet(wc, "posicao_ocupacao")
writeData(wc, "posicao_ocupacao", tab_v08)

# Salve o arquivo Excel
saveWorkbook(
  wc,
  file = "2025/graficos_2025/saidas/tabelas/tabelas_rendimento.xlsx", 
  overwrite = TRUE)

# formalidade -------------------------------------------------------------

wd <- createWorkbook()

addWorksheet(wd, "formalidade_ano_ES_SE_BR")
writeData(wd, "formalidade_ano_ES_SE_BR", tab_z1)

addWorksheet(wd, "segmentos_criativos")
writeData(wd, "segmentos_criativos", tab_z2)

addWorksheet(wd, "genero")
writeData(wd, "genero", tab_z3)

addWorksheet(wd, "cor_raca")
writeData(wd, "cor_raca", tab_z4)

addWorksheet(wd, "fx_etaria")
writeData(wd, "fx_etaria", tab_z5)

addWorksheet(wd, "instrucao")
writeData(wd, "instrucao", tab_z6)

addWorksheet(wd, "posicao_ocupacao")
writeData(wd, "posicao_ocupacao", tab_z7)

# Salve o arquivo Excel
saveWorkbook(
  wd,
  file = "2025/graficos_2025/saidas/tabelas/tabelas_formalidade.xlsx", 
  overwrite = TRUE)
