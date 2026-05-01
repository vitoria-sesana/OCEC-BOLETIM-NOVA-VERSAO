# tratamento reagrupando categorias por conta do nível de significância 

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

# agregando pardos e pretos em negros
base_final_tratada[, V2010_agrupada := fcase(
  V2010 == 1, "Branca",
  V2010 %in% c(2,4), "Negros",
  V2010 %in% c(3,5,9), "Demais",
  default = NA
)]

# ocupacao agrupamentos ---------------------------------------------------

base_final_tratada[, VD4008_corrigido := fifelse(
  VD4008 %in% c(2,3,6),
  "Demais",  VD4008
)]

