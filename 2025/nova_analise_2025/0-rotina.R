rm(list = ls())
# Rotina de eleaboração dos gráficos 2025


# pacotes -----------------------------------------------------------------
require(ggplot2)
require(data.table)
require(dplyr)

# configurações -----------------------------------------------------------
source("2025/nova_analise_2025/rotina/padrao-cores.R")
source("2025/nova_analise_2025/rotina/padrao-fontes.R")

## tamanho das fontes ------
tam_fonte <- 14
fonte_titulo <- "Degular Display Bold"
fonte_corpo <-"Karla Regular"

## tamanhos das imagens -------
plot_height = 12 #cm
plot_width = 16 #cm

## casas decimais -----------
decimais_total <- 1
decimais_prop <- 1
decimais <- 1

## nível de significancia 
nivel_significancia = 0.9 

# bases --------------------------------------------------------------------
# source("2025/nova_analise_2025/A-leitura-tratamento.R")
# source("2025/nova_analise_2025/B-tratamento.R")

dado <- arrow::read_parquet("2025/nova_analise_2025/z-bases/dados_ijsn_tratados.parquet")
dado[, CAT_COR_RACA_2 := ifelse(CAT_COR_RACA_2 == "Preta" | CAT_COR_RACA_2 == "Parda ", "Negros", CAT_COR_RACA_2 )]

# analises ----------------------------------------------------------------

source(
  "2025/nova_analise_2025/sec0-geral/sec0-es.R",
  encoding = "UTF-8"
)

source(
  "2025/nova_analise_2025/sec1-segmentos/seg1-gastronomia.R",
  encoding = "UTF-8"
)

source(
  "2025/nova_analise_2025/sec1-segmentos/seg2-tecnologia.R",
  encoding = "UTF-8"
)

source(
  "2025/nova_analise_2025/sec1-segmentos/seg3-cultura.R",
  encoding = "UTF-8"
)

source(
  "2025/nova_analise_2025/sec2-mulheres/mulheres.R",
  encoding = "UTF-8"
)

source(
  "2025/nova_analise_2025/sec3-racial/racial.R",
  encoding = "UTF-8"
)

# converter 
source("2025/nova_analise_2025/z-graficos/converter.R",   encoding = "UTF-8")


# visualizar --------------------------------------------------------------

dt_es_ocupadas
dt_es_serie_temporal
dt_es_segmentos
dt_es_renda
dt_es_formalidade
dt_es_sexo
dt_es_raca
dt_es_posicao
  dt_es_instrucao
dt_es_fx_etaria





dt_gastronomia_ocupacao_segmento
dt_gastronomia_renda
dt_gastronomia_formalidade
dt_gastronomia_sexo
dt_gastronomia_raca
dt_gastronomia_posicao
dt_gastronomia_instrucao
dt_gastronomia_fx_etaria


dt_tecnologia_ocupacao_segmento
dt_tecnologia_renda
dt_tecnologia_formalidade
dt_tecnologia_sexo
dt_tecnologia_raca
dt_tecnologia_posicao
dt_tecnologia_instrucao
dt_tecnologia_fx_etaria


dt_cultura_ocupacao_segmento
dt_cultura_renda
dt_cultura_formalidade
dt_cultura_sexo
dt_cultura_raca
dt_cultura_posicao
dt_cultura_instrucao
dt_cultura_fx_etaria


dt_mulheres_ocupadas
dt_mulheres_ocupacao_segmento
dt_mulheres_renda
dt_mulheres_formalidade
dt_mulheres_raca
dt_mulheres_posicao
dt_mulheres_instrucao
dt_mulheres_fx_etaria


dt_raca_ocupados[order(-percent)]
dt_raca_ocupacao_segmento[order(-percent)]
dt_raca_renda
dt_raca_formalidade[order(-percent)]
dt_raca_sexo[order(-percent)]
dt_raca_posicao[order(-percent)]
dt_raca_instrucao
dt_raca_fx_etaria


dt_gastronomia_instrucao
dt_tecnologia_instrucao
dt_cultura_instrucao
dt_mulheres_instrucao
dt_raca_instrucao

library(dplyr)

dados_unificados <- bind_rows(
  dt_gastronomia_instrucao %>% mutate(origem = "gastronomia"),
  dt_tecnologia_instrucao %>% mutate(origem = "tecnologia"),
  dt_cultura_instrucao %>% mutate(origem = "cultura"),
  dt_mulheres_instrucao %>% mutate(origem = "mulheres"),
  dt_raca_instrucao %>% mutate(origem = "raca")
)

install.packages("openxlsx")
library(openxlsx)

library(dplyr)

dt_es_fx_etaria <- dt_gastronomia_instrucao %>%
  select(1, percent)

wb <- createWorkbook()

addWorksheet(wb, "faixa_etaria")
writeData(wb, "faixa_etaria", dt_es_fx_etaria)

saveWorkbook(wb, "faixa_etaria.xlsx", overwrite = TRUE)





dt_tecnologia_instrucao <- dt_tecnologia_instrucao %>%
  select(1, percent)

dt_cultura_instrucao <- dt_cultura_instrucao %>%
  select(1, percent)

dt_mulheres_instrucao <- dt_mulheres_instrucao %>%
  select(1, percent)

dt_raca_instrucao <- dt_raca_instrucao %>%
  select(1, percent)

wb <- createWorkbook()

addWorksheet(wb, "gastronomia")
writeData(wb, "gastronomia", dt_gastronomia_instrucao)

addWorksheet(wb, "tecnologia")
writeData(wb, "tecnologia", dt_tecnologia_instrucao)

addWorksheet(wb, "cultura")
writeData(wb, "cultura", dt_cultura_instrucao)

addWorksheet(wb, "mulheres")
writeData(wb, "mulheres", dt_mulheres_instrucao)

addWorksheet(wb, "raca")
writeData(wb, "raca", dt_raca_instrucao)

saveWorkbook(wb, "dados_instrucao.xlsx", overwrite = TRUE)

