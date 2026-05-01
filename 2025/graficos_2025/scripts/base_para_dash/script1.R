library(openxlsx)

wb <- createWorkbook()

addWorksheet(wb, "cor_raca")
writeData(wb, "cor_raca", r4)

saveWorkbook(
  wb,
  file = "base_dash.xlsx", 
  overwrite = TRUE)
