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


# rotina ------------------------------------------------------------------

# leitura e tratamento
source(file = '2025/estimativas_2025/scripts/b-leitura.R', encoding = "UTF-8")
source(file = '2025/estimativas_2025/scripts/c-tratamento.R', encoding = "UTF-8")


# estimativas
source(file = '2025/estimativas_2025/scripts/d1-analise-ocupacao.R', encoding = "UTF-8")
source(file = '2025/estimativas_2025/scripts/d2-analise-rendimento.R', encoding = "UTF-8")
source(file = '2025/estimativas_2025/scripts/d3-analise-formalidade.R', encoding = "UTF-8")


# exportação
source(file = '2025/estimativas_2025/scripts/e-exportacao.R', encoding = "UTF-8")
