# tratamento

base_final <- arrow::read_parquet("2025/significancia_novas_analises/z-bases/base_pnad_2025.parquet") 

base_final_tratada <- base_final[UF == "32",]
rm(base_final) # mudar pra todos e comparar com o restante do brasil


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


# ocupacao segundo trabalho criativo e nao criativo -----------------------


base_final_tratada[, com_outros_trabalhos := fcase(
  (V4009 %in% c(2, 3)), "2 ou mais trabalhos",
  V4009 == 1, "Apenas 1 trabalho",
  default = NA
)]

base_final_tratada[, ocupacao_criativo_segundo_trabalho := fcase(
  (Setor_segundo_trabalho == "Criativo" & com_outros_trabalhos == "2 ou mais trabalhos"), "Segundo Trab Criativo",
  (Setor_segundo_trabalho != "Criativo" & com_outros_trabalhos == "2 ou mais trabalhos"), "Segundo Trab Não Criativo",
  default = NA
)]

# MULHERES ----------------------------------------------------------------

base_final_tratada[, V2007 := fcase(
  V2007 == "1", "Masculino",
  V2007 == "2", "Feminino",
  default = NA
)]
