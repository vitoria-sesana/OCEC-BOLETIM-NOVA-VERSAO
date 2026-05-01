# Rotina de eleaboração dos gráficos 2025

# base --------------------------------------------------------------------
source("2025/graficos_2025/scripts/c-manipulacao_preparacao.R")

# pacotes -----------------------------------------------------------------

library(ggplot2)
library(ggtext)
library(ggnewscale)
library(shadowtext)
library(hrbrthemes)
library(dplyr)
library(treemap)
library(grid)
library(svglite)
library(dplyr)
library(treemapify)


# parâmetros dos gráficos -------------------------------------------------
source("2025/graficos_2025/scripts/padrao-cores.R")
source("2025/graficos_2025/scripts/padrao-fontes.R")

tam_fonte <- 22
fonte_titulo <- "Degular Display Bold"
fonte_corpo <-"Karla Regular"
largura_grafico <- 14
altura_grafico <- 16
decimais <- 1

# rodando gráficos --------------------------------------------------------

# arquivos
arquivos_1_ocupacao <- 
  list.files(
    path = "2025/graficos_2025/scripts/sec1-ocupacao/",
    pattern = "\\.R$", 
    full.names = TRUE
    )

arquivos_2_rendimentos <- 
  list.files(
    path = "2025/graficos_2025/scripts/sec2-rendimento/",
    pattern = "\\.R$", 
    full.names = TRUE
  )

arquivos_3_formalidade <- 
  list.files(
    path = "2025/graficos_2025/scripts/sec3-formalidade/",
    pattern = "\\.R$", 
    full.names = TRUE
  )

# leitura dos arquivos
sapply(arquivos_1_ocupacao, source)
sapply(arquivos_2_rendimentos, source)
sapply(arquivos_3_formalidade, source)

# converter png
source("2025/graficos_2025/scripts/e-converter.R")



# saida excel -------------------------------------------------------------



r1
r2

total_criativos_temporal_es <- r1 

segmentos <- r2 %>%
  select(1, percent, label)

sexo <- r3 %>%
  select(1, percent)

raca <- r4 %>%
  select(1, percent, label)

instrucao <- r6 %>%
  select(1, percent)

ocupacao <- r7 %>%
  select(1, percent)

total_criativos_es_su_br_temporal <- r8 

install.packages("openxlsx")  # se necessário
library(openxlsx)

wb <- createWorkbook()

addWorksheet(wb, "total_temporal")
writeData(wb, "total_temporal", total_criativos_temporal_es)

addWorksheet(wb, "segmentos")
writeData(wb, "segmentos", segmentos)

addWorksheet(wb, "sexo")
writeData(wb, "sexo", sexo)

addWorksheet(wb, "raca")
writeData(wb, "raca", raca)

addWorksheet(wb, "instrucao")
writeData(wb, "instrucao", instrucao)

addWorksheet(wb, "ocupacao")
writeData(wb, "ocupacao", ocupacao)

addWorksheet(wb, "total_es_su_br")
writeData(wb, "total_es_su_br", total_criativos_es_su_br_temporal)

saveWorkbook(wb, "tabelas_criativos.xlsx", overwrite = TRUE)
