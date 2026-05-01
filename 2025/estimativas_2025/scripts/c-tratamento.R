# tratamento

base_final_tratada <- base_final[UF == "32",]
rm(base_final)

# segmentos agrupamentos --------------------------------------------------

base_final_tratada[, Segmento_Criativo_Agrupado_corrigido := fifelse(
  Segmento_Criativo_Agrupado %in% c("Mídia", 
                                    "Patrimônio e Artes"), 
  "Demais", Segmento_Criativo_Agrupado
)]

# cor/raca agrupamentos ---------------------------------------------------

base_final_tratada[, V2010_corrigido := fifelse(
  V2010 %in% c(3,5,9), 
  "Demais",  V2010
)]

# # ocupacao agrupamentos ---------------------------------------------------

base_final_tratada[, VD4008_corrigido := fifelse(
  VD4008 %in% c(2,3,6),
  "Demais",  VD4008
)]

# idade -------------------------------------------------------------------

base_final_tratada[, fx_etaria := fcase(
  V2009 >= 0 & V2009 <= 13, "0 a 13 anos",
  V2009 == 14, "14 anos",
  V2009 >= 15 & V2009 <= 17, "15 a 17 anos",
  V2009 >= 18 & V2009 <= 24, "18 a 24 anos",
  V2009 >= 25 & V2009 <= 29, "25 a 29 anos",
  V2009 >= 30 & V2009 <= 39, "30 a 39 anos",
  V2009 >= 40 & V2009 <= 49, "40 a 49 anos",
  V2009 >= 50 & V2009 <= 64, "50 a 59 anos",
  V2009 >= 65, "65 anos ou mais",
  default = NA
)]

base_final_tratada[, idade := fcase(
  V2009 <= 29, "Jovens",
  V2009 >= 30 & V2009 <= 64, "Adultos",
  V2009 >= 65, "Idosos",
  default = NA
)]

# formalidade -------------------------------------------------------------

base_final_tratada[, formalidade := fcase(
  VD4009 %in% c("01", "03", "05", "07"), "Formal",
  VD4009 %in% c("02", "04", "06", "10"), "Informal",
  (VD4009 %in% c("08", "09")) & (V4019 == "2" & VD4012 == "2"), "Informal",
  (VD4009 %in% c("08", "09") & V4019 != "2") | (VD4009 %in% c("08", "09") & VD4012 != "2"), "Formal",
  default = NA
)]

# ocupacao criativo e nao criativo ----------------------------------------

base_final_tratada[, ocupacao_criativo := fcase(
  (Setor == "Criativo" & VD4002 == 1), "Criativo",
  (is.na(Setor) & VD4002 == 1), "Não Criativo",
  default = NA
)]

# preparacao analise ------------------------------------------------------

base_design <- 
  PNADcIBGE::pnadc_design(
    as_tibble(base_final_tratada)
  )

# PNADcIBGE::pnadc_deflator()
