# install.packages("openxlsx")
library(openxlsx)


gastronomia <- list(
  ocupacao_segmento = dt_gastronomia_ocupacao_segmento,
  renda = dt_gastronomia_renda,
  formalidade = dt_gastronomia_formalidade,
  sexo = dt_gastronomia_sexo,
  raca = dt_gastronomia_raca,
  posicao = dt_gastronomia_posicao,
  instrucao = dt_gastronomia_instrucao,
  fx_etaria = dt_gastronomia_fx_etaria
)

tecnologia <- list(
  ocupacao_segmento = dt_tecnologia_ocupacao_segmento,
  renda = dt_tecnologia_renda,
  formalidade = dt_tecnologia_formalidade,
  sexo = dt_tecnologia_sexo,
  raca = dt_tecnologia_raca,
  posicao = dt_tecnologia_posicao,
  instrucao = dt_tecnologia_instrucao,
  fx_etaria = dt_tecnologia_fx_etaria
)

cultura <- list(
  ocupacao_segmento = dt_cultura_ocupacao_segmento,
  renda = dt_cultura_renda,
  formalidade = dt_cultura_formalidade,
  sexo = dt_cultura_sexo,
  raca = dt_cultura_raca,
  posicao = dt_cultura_posicao,
  instrucao = dt_cultura_instrucao,
  fx_etaria = dt_cultura_fx_etaria
)

mulheres <- list(
  ocupadas = dt_mulheres_ocupadas,
  ocupacao_segmento = dt_mulheres_ocupacao_segmento,
  renda = dt_mulheres_renda,
  formalidade = dt_mulheres_formalidade,
  raca = dt_mulheres_raca,
  posicao = dt_mulheres_posicao,
  instrucao = dt_mulheres_instrucao,
  fx_etaria = dt_mulheres_fx_etaria
)

raca <- list(
  ocupados = dt_raca_ocupados,
  ocupacao_segmento = dt_raca_ocupacao_segmento,
  renda = dt_raca_renda,
  formalidade = dt_raca_formalidade,
  sexo = dt_raca_sexo,
  posicao = dt_raca_posicao,
  instrucao = dt_raca_instrucao,
  fx_etaria = dt_raca_fx_etaria
)


criar_excel <- function(lista_tabelas, nome_arquivo){
  
  wb <- createWorkbook()
  
  for(nome in names(lista_tabelas)){
    
    addWorksheet(wb, nome)
    
    writeData(
      wb,
      sheet = nome,
      lista_tabelas[[nome]]
    )
    
  }
  
  saveWorkbook(wb, nome_arquivo, overwrite = TRUE)
}

criar_excel(gastronomia, "2025/nova_analise_2025/z-tabelas/gastronomia.xlsx")
criar_excel(tecnologia, "2025/nova_analise_2025/z-tabelas/tecnologia.xlsx")
criar_excel(cultura, "2025/nova_analise_2025/z-tabelas/cultura.xlsx")
criar_excel(mulheres, "2025/nova_analise_2025/z-tabelas/mulheres.xlsx")
criar_excel(raca, "2025/nova_analise_2025/z-tabelas/raca.xlsx")
