# exportação das estimativas e seus intervalos de confiança

# ocupação ----------------------------------------------------------------

xlsx_ocupacao <- createWorkbook()

addWorksheet(
  xlsx_ocupacao,
  "Criativos e Não Criativos")
writeData(
  xlsx_ocupacao,
  "Criativos e Não Criativos",
  s1t1)

addWorksheet(
  xlsx_ocupacao,
  "Segmentos Criativos")
writeData(
  xlsx_ocupacao,
  "Segmentos Criativos",
  s1t2
  )

addWorksheet(
  xlsx_ocupacao,
  "Segmentos Criativos Sugerido")
writeData(
  xlsx_ocupacao,
  "Segmentos Criativos Sugerido",
  s1t2_corrigido
)

addWorksheet(
  xlsx_ocupacao,
  "Gênero")
writeData(
  xlsx_ocupacao,
  "Gênero",
  s1t3
)

addWorksheet(
  xlsx_ocupacao,
  "Cor ou raça")
writeData(
  xlsx_ocupacao,
  "Cor ou raça",
  s1t4
)

addWorksheet(
  xlsx_ocupacao,
  "Cor ou raça Sugerido")
writeData(
  xlsx_ocupacao,
  "Cor ou raça Sugerido",
  s1t4_corrigido
)

addWorksheet(
  xlsx_ocupacao,
  "Faixa etária")
writeData(
  xlsx_ocupacao,
  "Faixa etária",
  s1t5
)

addWorksheet(
  xlsx_ocupacao,
  "Sugestão faixa etária")
writeData(
  xlsx_ocupacao,
  "Sugestão faixa etária",
  s1t5_2
)

addWorksheet(
  xlsx_ocupacao,
  "Instrução")
writeData(
  xlsx_ocupacao,
  "Instrução",
  s1t6
)

addWorksheet(
  xlsx_ocupacao,
  "Posição na ocupação")
writeData(
  xlsx_ocupacao,
  "Posição na ocupação",
  s1t7
)

addWorksheet(
  xlsx_ocupacao,
  "Posição na ocupação Sugerido")
writeData(
  xlsx_ocupacao,
  "Posição na ocupação Sugerido",
  s1t7_corrigido
)

# rendimento --------------------------------------------------------------

xlsx_rendimento <- createWorkbook()

addWorksheet(
  xlsx_rendimento,
  "ES2025")
writeData(
  xlsx_rendimento,
  "ES2025",
  s2t1
  )


addWorksheet(
  xlsx_rendimento,
  "Criativos e Não Criativos")
writeData(
  xlsx_rendimento,
  "Criativos e Não Criativos",
  s2t2
  )

addWorksheet(
  xlsx_rendimento,
  "Segmentos Criativos")
writeData(
  xlsx_rendimento,
  "Segmentos Criativos",
  s2t3
)

addWorksheet(
  xlsx_rendimento,
  "Segmentos Criativos sugerido")
writeData(
  xlsx_rendimento,
  "Segmentos Criativos sugerido",
  s2t3_corrigido
)

addWorksheet(
  xlsx_rendimento,
  "Gênero")
writeData(
  xlsx_rendimento,
  "Gênero",
  s2t4
)

addWorksheet(
  xlsx_rendimento,
  "Cor ou raça")
writeData(
  xlsx_rendimento,
  "Cor ou raça",
  s2t5
)


addWorksheet(
  xlsx_rendimento,
  "Cor ou raça sugerido")
writeData(
  xlsx_rendimento,
  "Cor ou raça sugerido",
  s2t5_corrigido
)

addWorksheet(
  xlsx_rendimento,
  "Faixa etária")
writeData(
  xlsx_rendimento,
  "Faixa etária",
  s2t6
)

addWorksheet(
  xlsx_rendimento,
  "Sugestão faixa etária")
writeData(
  xlsx_rendimento,
  "Sugestão faixa etária",
  s2t6_2
)

addWorksheet(
  xlsx_rendimento,
  "Instrução")
writeData(
  xlsx_rendimento,
  "Instrução",
  s2t7
)

addWorksheet(
  xlsx_rendimento,
  "Posição na ocupação")
writeData(
  xlsx_rendimento,
  "Posição na ocupação",
  s2t8
)

addWorksheet(
  xlsx_rendimento,
  "Posição na ocupação sugerida")
writeData(
  xlsx_rendimento,
  "Posição na ocupação sugerida",
  s2t8_corrigido
)


# formalidade -------------------------------------------------------------


xlsx_formalidade <- createWorkbook()

addWorksheet(
  xlsx_formalidade,
  "ES2025")
writeData(
  xlsx_formalidade,
  "ES2025",
  s3t1
)


addWorksheet(
  xlsx_formalidade,
  "Criativos e Não Criativos")
writeData(
  xlsx_formalidade,
  "Criativos e Não Criativos",
  s3t2
)

addWorksheet(
  xlsx_formalidade,
  "Segmentos Criativos")
writeData(
  xlsx_formalidade,
  "Segmentos Criativos",
  s3t3
)

addWorksheet(
  xlsx_formalidade,
  "Segmentos Criativos sugerido")
writeData(
  xlsx_formalidade,
  "Segmentos Criativos sugerido",
  s3t3_corrigido
)

addWorksheet(
  xlsx_formalidade,
  "Gênero")
writeData(
  xlsx_formalidade,
  "Gênero",
  s3t4
)

addWorksheet(
  xlsx_formalidade,
  "Cor ou raça")
writeData(
  xlsx_formalidade,
  "Cor ou raça",
  s3t5
)

addWorksheet(
  xlsx_formalidade,
  "Cor ou raça sugerida")
writeData(
  xlsx_formalidade,
  "Cor ou raça sugerida",
  s3t5_corrigido
)

addWorksheet(
  xlsx_formalidade,
  "Faixa etária")
writeData(
  xlsx_formalidade,
  "Faixa etária",
  s3t6
)

addWorksheet(
  xlsx_formalidade,
  "Sugestão faixa etária")
writeData(
  xlsx_formalidade,
  "Sugestão faixa etária",
  s3t6_2
)

addWorksheet(
  xlsx_formalidade,
  "Instrução")
writeData(
  xlsx_formalidade,
  "Instrução",
  s3t7
)

addWorksheet(
  xlsx_formalidade,
  "Posição na ocupação")
writeData(
  xlsx_formalidade,
  "Posição na ocupação",
  s3t8
)

addWorksheet(
  xlsx_formalidade,
  "Posição na ocupação Sugerida")
writeData(
  xlsx_formalidade,
  "Posição na ocupação Sugerida",
  s3t8_corrigido
)


# saídas ------------------------------------------------------------------


# ocupacao
saveWorkbook(
  xlsx_ocupacao,
  file = "2025/estimativas_2025/saidas/estimativas_012025_proporcao_ocupacao_.xlsx",
  overwrite = TRUE)

# rendimento
saveWorkbook(
  xlsx_rendimento,
  file = "2025/estimativas_2025/saidas/estimativas_022025_rendimento_medio.xlsx",
  overwrite = TRUE)

# formalidade
saveWorkbook(
  xlsx_formalidade,
  file = "2025/estimativas_2025/saidas/estimativas_032025_proporcao_formalidade.xlsx",
  overwrite = TRUE)

