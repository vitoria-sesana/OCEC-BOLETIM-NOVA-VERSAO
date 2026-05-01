# leitura

# unzip  ------------------------------------------------------------------

# unzip (
#   zipfile = "2025/estimativas_2025/bases/PNAD012025/Dicionario_e_input.zip" ,
#   exdir = "2025/estimativas_2025/bases/PNAD012025/Dicionario_e_input"
# )
# 
# unzip (
#   zipfile = "2025/estimativas_2025/bases/PNAD022025/Dicionario_e_input.zip" ,
#   exdir = "2025/estimativas_2025/bases/PNAD022025/Dicionario_e_input"
# )
# 
# unzip (
#   zipfile = "2025/estimativas_2025/bases/PNAD032025/Dicionario_e_input.zip" ,
#   exdir = "2025/estimativas_2025/bases/PNAD032025/Dicionario_e_input"
# )
# 
# unzip (
#   zipfile = "2025/estimativas_2025/bases/PNAD042025/Dicionario_e_input.zip" ,
#   exdir = "2025/estimativas_2025/bases/PNAD042025/Dicionario_e_input"
# )


# dicionario --------------------------------------------------------------
dicionario <- 
  readxl::read_xlsx(
    "2025/estimativas_2025/bases/Cnae Domiciliar 2.0 Segmentos Criativos BASE IJSN ATUALIZADA DEZ2024.xlsx",
    sheet = "tabela"
  ) %>% 
  mutate(
    Classe = as.character(Classe)
  )

dicionario_segundo_trabalho <- 
  dicionario %>% 
  rename_with(
    ~ paste0(.x, "_segundo_trabalho"),
    .cols = -Classe   # coluna que NÃO será alterada
  )


# 1º trimestre ------------------------------------------------------------

b1 <- 
  PNADcIBGE::read_pnadc(
    microdata = "2025/estimativas_2025/bases/PNAD012025/PNADC_012025.txt", 
    input_txt = "2025/estimativas_2025/bases/PNAD012025/Dicionario_e_input/input_PNADC_trimestral.txt",
    vars = c("V4013", # Código da principal atividade desse negócio/empresa 	código	Ver "Composição dos Grupamentos de Atividade" e “Relação de Códigos de Atividades” da CNAE-Domiciliar  
             "V2007", # sexo 1 homem 2 mulher
             "V2010", # cor/raça
             "V2009", # idade
             "VD3004", # nível de instrução
             "VD4008", # posição na ocupação
             "VD4016", # rendimento habitual
             "VD4002", # 1 pessoa ocupada 2 pessoa desocupada
             "VD4009", # formalidade
             "V4019", # previdencia
             "VD4012", # previdencia
             
             ## MULHER ----
             # "V2005", # Condição no domicílio 
             "VD2002", # Condição no domicílio agregada
             "VD4030", # Motivo pelo qual não procurou trabalho (pessoas ocupadas) # 1 e/ou 3 
             "V40121", # Trabalhador não remunerado
             # "VD2004", # Espécie de unidade doméstrica
             
             ## trabalho doméstico -----
             "V4012", # posição na ocupação - # 7: familiar trabalhador não remunerado
             "V4043",
             "V40431", # trabalhador familiar não remunerado??
             
             ## trabalhos primários e secundários ----
             "V4009", # qntd de trabalhos distintos na semana de referência
             "V4044", # código do trablho secundário CNAE
             "V4010", # código da ocupação CBO
             "V4056", # horas trabalhadas normalmente no trabalho secundário
             
             ## Outros -----
             "V3001", # sabe ler e escrever?
             #"V4039", # quantas horas trabalhadas no trabalho principal
             "VD4014" # horas efetivas trabalhas na semana de referência do trab princial
    )
  )


# 2º trimestre ------------------------------------------------------------

b2 <- 
  PNADcIBGE::read_pnadc(
    microdata = "2025/estimativas_2025/bases/PNAD022025/PNADC_022025.txt", 
    input_txt = "2025/estimativas_2025/bases/PNAD022025/Dicionario_e_input/input_PNADC_trimestral.txt",
    vars = c("V4013", # Código da principal atividade desse negócio/empresa 	código	Ver "Composição dos Grupamentos de Atividade" e “Relação de Códigos de Atividades” da CNAE-Domiciliar  
             "V2007", # sexo
             "V2010", # cor/raça
             "V2009", # idade
             "VD3004", # nível de instrução
             "VD4008", # posição na ocupação
             "VD4016", # rendimento habitual
             "VD4002", # 1 pessoa ocupada 2 pessoa desocupada
             "VD4009", # formalidade
             "V4019", # previdencia
             "VD4012", # previdencia
             
             ## MULHER ----
             # "V2005", # Condição no domicílio 
             "VD2002", # Condição no domicílio agregada
             "VD4030", # Motivo pelo qual não procurou trabalho (pessoas ocupadas) # 1 e/ou 3 
             "V40121", # Trabalhador não remunerado
             # "VD2004", # Espécie de unidade doméstrica
             
             ## trabalho doméstico -----
             "V4012", # posição na ocupação - # 7: familiar trabalhador não remunerado
             "V4043",
             "V40431", # trabalhador familiar não remunerado??
             
             ## trabalhos primários e secundários ----
             "V4009", # qntd de trabalhos distintos na semana de referência
             "V4044", # código do trablho secundário CNAE
             "V4010", # código da ocupação CBO
             "V4056", # horas trabalhadas normalmente no trabalho secundário
             
             ## Outros -----
             "V3001", # sabe ler e escrever?
             #"V4039", # quantas horas trabalhadas no trabalho principal
             "VD4014" # horas efetivas trabalhas na semana de referência do trab princial
    )
  )

# 3º trimestre ------------------------------------------------------------

b3 <- 
  PNADcIBGE::read_pnadc(
    microdata = "2025/estimativas_2025/bases/PNAD032025/PNADC_032025.txt", 
    input_txt = "2025/estimativas_2025/bases/PNAD032025/Dicionario_e_input/input_PNADC_trimestral.txt",
    vars = c("V4013", # Código da principal atividade desse negócio/empresa 	código	Ver "Composição dos Grupamentos de Atividade" e “Relação de Códigos de Atividades” da CNAE-Domiciliar  
             "V2007", # sexo
             "V2010", # cor/raça
             "V2009", # idade
             "VD3004", # nível de instrução
             "VD4008", # posição na ocupação
             "VD4016", # rendimento habitual
             "VD4002", # 1 pessoa ocupada 2 pessoa desocupada
             "VD4009", # formalidade
             "V4019", # previdencia
             "VD4012", # previdencia
             
             ## MULHER ----
             # "V2005", # Condição no domicílio 
             "VD2002", # Condição no domicílio agregada
             "VD4030", # Motivo pelo qual não procurou trabalho (pessoas ocupadas) # 1 e/ou 3 
             "V40121", # Trabalhador não remunerado
             # "VD2004", # Espécie de unidade doméstrica
             
             ## trabalho doméstico -----
             "V4012", # posição na ocupação - # 7: familiar trabalhador não remunerado
             "V4043",
             "V40431", # trabalhador familiar não remunerado??
             
             ## trabalhos primários e secundários ----
             "V4009", # qntd de trabalhos distintos na semana de referência
             "V4044", # código do trablho secundário CNAE
             "V4010", # código da ocupação CBO
             "V4056", # horas trabalhadas normalmente no trabalho secundário
             
             ## Outros -----
             "V3001", # sabe ler e escrever?
             #"V4039", # quantas horas trabalhadas no trabalho principal
             "VD4014" # horas efetivas trabalhas na semana de referência do trab princial
    )
  )


# 4º trimestre ------------------------------------------------------------

b4 <- 
  PNADcIBGE::read_pnadc(
    microdata = "2025/estimativas_2025/bases/PNAD042025/PNADC_042025.txt", 
    input_txt = "2025/estimativas_2025/bases/PNAD042025/Dicionario_e_input/input_PNADC_trimestral.txt",
    vars = c("V4013", # Código da principal atividade desse negócio/empresa 	código	Ver "Composição dos Grupamentos de Atividade" e “Relação de Códigos de Atividades” da CNAE-Domiciliar  
             "V2007", # sexo
             "V2010", # cor/raça
             "V2009", # idade
             "VD3004", # nível de instrução
             "VD4008", # posição na ocupação
             "VD4016", # rendimento habitual
             "VD4002", # 1 pessoa ocupada 2 pessoa desocupada
             "VD4009", # formalidade
             "V4019", # previdencia
             "VD4012", # previdencia
             
             ## MULHER ----
             # "V2005", # Condição no domicílio 
             "VD2002", # Condição no domicílio agregada
             "VD4030", # Motivo pelo qual não procurou trabalho (pessoas ocupadas) # 1 e/ou 3 
             "V40121", # Trabalhador não remunerado
             # "VD2004", # Espécie de unidade doméstrica
             
             ## trabalho doméstico -----
             "V4012", # posição na ocupação - # 7: familiar trabalhador não remunerado
             "V4043",
             "V40431", # trabalhador familiar não remunerado??
             
             ## trabalhos primários e secundários ----
             "V4009", # qntd de trabalhos distintos na semana de referência
             "V4044", # código do trablho secundário CNAE
             "V4010", # código da ocupação CBO
             "V4056", # horas trabalhadas normalmente no trabalho secundário
             
             ## Outros -----
             "V3001", # sabe ler e escrever?
             #"V4039", # quantas horas trabalhadas no trabalho principal
             "VD4014" # horas efetivas trabalhas na semana de referência do trab princial
    )
  )
# 2025 --------------------------------------------------------------------

b2025 <-
  rbindlist(
    list(
      b1, 
      b2,
      b3, 
      b4
    ),
    use.names = TRUE, 
    fill = TRUE)

rm(b1,b2,b3,b4)

# base final --------------------------------------------------------------

base_final <- 
  merge(b2025, 
        dicionario,
        by.x = "V4013", 
        by.y = "Classe", all.x = TRUE)

rm(b2025)

base_final <-
  merge(
    base_final,
    dicionario_segundo_trabalho,
    by.x = "V4044",
    by.y = "Classe", all.x = TRUE
  )


# saída -------------------------------------------------------------------

arrow::write_parquet(base_final, "2025/significancia_novas_analises/z-bases/base_pnad_2025.parquet") 

# base_final$Setor %>% table
# base_final$Segmento_Criativo_Agrupado %>% table
# base_final$Segmento_Criativo %>% table

# base_final$Setor_segundo_trabalho %>% table
# base_final$Segmento_Criativo_Agrupado_segundo_trabalho %>% table
# base_final$Segmento_Criativo_Agrupado_segundo_trabalho %>% table
