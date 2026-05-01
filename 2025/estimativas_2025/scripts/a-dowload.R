# Dowload PNADc 2025 - 1º, 2º, 3º e 4º trimestres
# rodar apenas 1 vez
# ctrl+f e trocar 2024 por 2025

# dowload -----------------------------------------------------------------

ano <- 2025 

PNADcIBGE::get_pnadc(ano,
                     quarter = 1,
                     deflator = TRUE,
                     design = TRUE, savedir = "2025/estimativas_2025/bases/PNAD012025/")

PNADcIBGE::get_pnadc(ano,
                     quarter = 2,
                     deflator = TRUE,
                     design = TRUE, savedir = "2025/estimativas_2025/bases/PNAD022025/")

PNADcIBGE::get_pnadc(ano,
                     quarter = 3,
                     deflator = TRUE,
                     design = TRUE, savedir = "2025/estimativas_2025/bases/PNAD032025/")

PNADcIBGE::get_pnadc(ano,
                     quarter = 4,
                     deflator = TRUE,
                     design = TRUE, savedir = "2025/estimativas_2025/bases/PNAD042025/")



# Error in as.environment(where) : 
# nenhum item "package:PNADcIBGE" na lista de procura