rm(list = ls())
# certifique-se de modificar os anos nos códigos e nos nomes das pastas

# download das bases ------------------------------------------------------
########################
# RODAR APENAS UMA VEZ #
# source(file = '2025/estimativas_2025/scripts/a-dowload.R', encoding = "UTF-8")
########################


# pacotes -----------------------------------------------------------------
library(data.table)
library(dplyr)
library(tidyverse)
library(readr)
library(survey)
library(srvyr)
library(PNADcIBGE)  
library(openxlsx)


# variaveis ---------------------------------------------------------------
nivel_confianca = 0.9
decimais_total = 0
decimais_prop = 1

# rotina ------------------------------------------------------------------

# leitura e tratamento
# source(file = '2025/significancia_novas_analises/A-leitura.R', encoding = "UTF-8")

source(file = '2025/significancia_novas_analises/B-tratamento.R', encoding = "UTF-8")


source(file = '2025/significancia_novas_analises/B2-tratamento-pos-analise.R', encoding = "UTF-8")


source(file = '2025/significancia_novas_analises/C-base-delineamento.R', encoding = "UTF-8")

rm(list = setdiff(ls(), c("base_design_anual", "nivel_confianca", 
                          "decimais_total", "decimais_prop")))
# analises ----------------------------------------------------------------


source(file = '2025/significancia_novas_analises/SIG0-geral-ES.R', encoding = "UTF-8")

rm(list = setdiff(ls(), c("base_design_anual", "nivel_confianca", 
                          "decimais_total", "decimais_prop")))

source(file = '2025/significancia_novas_analises/SIG1-gastronomia.R', encoding = "UTF-8")

rm(list = setdiff(ls(), c("base_design_anual", "nivel_confianca", 
                          "decimais_total", "decimais_prop")))

source(file = '2025/significancia_novas_analises/SIG2-tecnologia.R', encoding = "UTF-8")

rm(list = setdiff(ls(), c("base_design_anual", "nivel_confianca", 
                          "decimais_total", "decimais_prop")))

source(file = '2025/significancia_novas_analises/SIG3-cultura.R', encoding = "UTF-8")

rm(list = setdiff(ls(), c("base_design_anual", "nivel_confianca", 
                          "decimais_total", "decimais_prop")))

source(file = '2025/significancia_novas_analises/SIG4-mulheres.R', encoding = "UTF-8")

rm(list = setdiff(ls(), c("base_design_anual", "nivel_confianca", 
                          "decimais_total", "decimais_prop")))

source(file = '2025/significancia_novas_analises/SIG4-mulheres-outras-info.R', encoding = "UTF-8")


rm(list = setdiff(ls(), c("base_design_anual", "nivel_confianca", 
                          "decimais_total", "decimais_prop")))

source(file = '2025/significancia_novas_analises/SIG5-negros-outras-info.R', encoding = "UTF-8")

rm(list = setdiff(ls(), c("base_design_anual", "nivel_confianca", 
                          "decimais_total", "decimais_prop")))

source(file = '2025/significancia_novas_analises/SIG5-negros.R', encoding = "UTF-8")

rm(list = setdiff(ls(), c("base_design_anual", "nivel_confianca", 
                          "decimais_total", "decimais_prop")))

source(file = '2025/significancia_novas_analises/SIG6-segundo-emprego-geral.R', encoding = "UTF-8")

rm(list = setdiff(ls(), c("base_design_anual", "nivel_confianca", 
                          "decimais_total", "decimais_prop")))

source(file = '2025/significancia_novas_analises/SIG6-segundo-emprego-criativos.R', encoding = "UTF-8")

rm(list = setdiff(ls(), c("base_design_anual", "nivel_confianca", 
                          "decimais_total", "decimais_prop")))


