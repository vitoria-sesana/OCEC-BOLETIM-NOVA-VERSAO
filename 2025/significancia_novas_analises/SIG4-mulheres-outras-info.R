# 1) Condicção domiciliar -------------------------------------------------------------------

## total ----

total_condicao_domic_femi <- 
  svytotal(
    ~ VD2002,
    design = subset(base_design_anual, 
                    ocupacao_criativo == "Criativo" &
                      VD4002 == "1" & V2007 == "Feminino"
                      ),
    na.rm = TRUE
  )

ic_total_condicao_domic_femi<-
  confint(
    object = total_condicao_domic_femi, 
    level = nivel_confianca
  )

total_condicao_domic_femi 
ic_total_condicao_domic_femi

total_condicao_domic_femi <- as.data.frame(total_condicao_domic_femi)

tab_total_condicao_domic_femi <- 
  cbind(
    total_condicao_domic_femi,
    ic_total_condicao_domic_femi
  ) %>% 
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "VD2002")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Total" = "total",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  mutate(
    Categoria = case_when(
      Categoria == "01" ~	"Pessoa responsável",
      Categoria == "02" ~	"Cônjuge ou companheiro(a)",
      Categoria == "03" ~	"Filho(a)",
      Categoria == "04" ~	"Enteado(a)",
      Categoria == "05" ~	"Genro ou nora",
      Categoria == "06" ~	"Pai, mãe, padrasto ou madrasta",
      Categoria == "07" ~	"Sogro(a)",
      Categoria == "08" ~	"Neto(a)",
      Categoria == "09" ~	"Bisneto(a)",
      Categoria == "10" ~	"Irmão ou irmã",
      Categoria == "11" ~	"Avô ou avó",
      Categoria == "12" ~	"Outro parente",
      Categoria == "13" ~	"Agregado(a)",
      Categoria == "14" ~	"Convivente",
      Categoria == "15" ~	"Pensionista",
      Categoria == "16" ~	"Empregado(a) doméstico(a)",
      Categoria == "17" ~	"Parente do(a) empregado(a) doméstico(a)"
    )
  ) %>% 
  arrange(desc(`Total`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x, decimais_prop)))

tab_total_condicao_domic_femi


## proporção ----

prop_condicao_domic <- 
  svymean(
    ~ VD2002,
    design = subset(base_design_anual, 
                    ocupacao_criativo == "Criativo" &
                      VD4002 == "1" & V2007 == "Feminino"
    ),
    na.rm = TRUE
  )

ic_prop_condicao_domic <-
  confint(
    object = prop_condicao_domic, 
    level = nivel_confianca
  )

prop_condicao_domic 
ic_prop_condicao_domic

prop_condicao_domic <- as.data.frame(prop_condicao_domic)

tab_prop_condicao_domic <- 
  cbind(
    prop_condicao_domic,
    ic_prop_condicao_domic
  ) %>% 
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "VD2002")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Proporção" = "mean",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  mutate(
    Categoria = case_when(
      Categoria == "01" ~	"Pessoa responsável",
      Categoria == "02" ~	"Cônjuge ou companheiro(a)",
      Categoria == "03" ~	"Filho(a)",
      Categoria == "04" ~	"Enteado(a)",
      Categoria == "05" ~	"Genro ou nora",
      Categoria == "06" ~	"Pai, mãe, padrasto ou madrasta",
      Categoria == "07" ~	"Sogro(a)",
      Categoria == "08" ~	"Neto(a)",
      Categoria == "09" ~	"Bisneto(a)",
      Categoria == "10" ~	"Irmão ou irmã",
      Categoria == "11" ~	"Avô ou avó",
      Categoria == "12" ~	"Outro parente",
      Categoria == "13" ~	"Agregado(a)",
      Categoria == "14" ~	"Convivente",
      Categoria == "15" ~	"Pensionista",
      Categoria == "16" ~	"Empregado(a) doméstico(a)",
      Categoria == "17" ~	"Parente do(a) empregado(a) doméstico(a)"
    )
  ) %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))

tab_prop_condicao_domic

# 2) Verificando se há Trabalho nao remunerado -------------------------------------------------------------------

## total ----

total_tem_trab_n_remu <- 
  svytotal(
    ~ V4012,
    design = subset(base_design_anual, 
                    ocupacao_criativo == "Criativo" &
                      VD4002 == "1" & V2007 == "Feminino"
    ),
    na.rm = TRUE
  )

ic_total_tem_trab_n_remu <-
  confint(
    object = total_tem_trab_n_remu, 
    level = nivel_confianca
  )

total_tem_trab_n_remu 
ic_total_tem_trab_n_remu

total_tem_trab_n_remu <- as.data.frame(total_tem_trab_n_remu)

tab_total_tem_trab_n_remu <- 
  cbind(
    total_tem_trab_n_remu,
    ic_total_tem_trab_n_remu
  ) %>% 
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "V4012")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Total" = "total",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  mutate(
    Categoria = case_when(
      Categoria == "1" ~	"Trabalhador doméstico",
      Categoria == "2" ~	"Militar do exército, da marinha, da aeronáutica, da polícia militar ou do corpo de bombeiros militar",
      Categoria == "3" ~	"Empregado do setor privado",
      Categoria == "4" ~	"Empregado do setor público (inclusive empresas de economia mista)",
      Categoria == "5" ~	"Empregador",
      Categoria == "6" ~	"Conta própria",
      Categoria == "7" ~	"Trabalhador familiar não remunerado"
    )
  ) %>% 
  arrange(desc(`Total`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x, decimais_prop)))



tab_total_tem_trab_n_remu

## proporção -----

prop_tem_trab_n_remu  <- 
  svymean(
    ~ V4012,
    design = subset(base_design_anual, 
                    ocupacao_criativo == "Criativo" &
                      VD4002 == "1" & V2007 == "Feminino"
    ),
    na.rm = TRUE
  )

ic_prop_tem_trab_n_remu <-
  confint(
    object = prop_tem_trab_n_remu, 
    level = nivel_confianca
  )

prop_tem_trab_n_remu 
ic_prop_tem_trab_n_remu

prop_tem_trab_n_remu <- as.data.frame(prop_tem_trab_n_remu)

tab_prop_tem_trab_n_remu <- 
  cbind(
    prop_tem_trab_n_remu,
    ic_prop_tem_trab_n_remu
  ) %>% 
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "V4012")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Proporção" = "mean",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>%
  mutate(
    Categoria = case_when(
      Categoria == "1" ~	"Trabalhador doméstico",
      Categoria == "2" ~	"Militar do exército, da marinha, da aeronáutica, da polícia militar ou do corpo de bombeiros militar",
      Categoria == "3" ~	"Empregado do setor privado",
      Categoria == "4" ~	"Empregado do setor público (inclusive empresas de economia mista)",
      Categoria == "5" ~	"Empregador",
      Categoria == "6" ~	"Conta própria",
      Categoria == "7" ~	"Trabalhador familiar não remunerado"
    )
  )    %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))


tab_prop_tem_trab_n_remu


# 3) Tipo de Trabalho nao remunerado -------------------------------------------------------------------

## total ----

total_tip_trab_n_remu <- 
  svytotal(
    ~ V40121,
    design = subset(base_design_anual, 
                    ocupacao_criativo == "Criativo" &
                      VD4002 == "1" & V2007 == "Feminino"
    ),
    na.rm = TRUE
  )

ic_total_tip_trab_n_remu <-
  confint(
    object = total_tip_trab_n_remu, 
    level = nivel_confianca
  )

total_tip_trab_n_remu 
ic_total_tip_trab_n_remu

total_tip_trab_n_remu <- as.data.frame(total_tip_trab_n_remu)

tab_total_tip_trab_n_remu<- 
  cbind(
    total_tip_trab_n_remu,
    ic_total_tip_trab_n_remu
  ) %>% 
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "V40121")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Total" = "total",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  mutate(
    Categoria = case_when(
      Categoria == "1" ~	"Em ajuda a conta própria ou empregador",
      Categoria == "2" ~	"Em ajuda a empregado ",
      Categoria == "3" ~	"Em ajuda a trabalhador doméstico"
    )
  ) %>% 
  arrange(desc(`Total`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x, decimais_prop)))


tab_total_tip_trab_n_remu

# não teve trabalhador domestico

## proporção -----

prop_tip_trab_n_remu <- 
  svymean(
    ~ V40121,
    design = subset(base_design_anual, 
                    ocupacao_criativo == "Criativo" &
                      VD4002 == "1" & V2007 == "Feminino"
    ),
    na.rm = TRUE
  )

ic_prop_tip_trab_n_remu <-
  confint(
    object = prop_tip_trab_n_remu, 
    level = nivel_confianca
  )

prop_tip_trab_n_remu 
ic_prop_tip_trab_n_remu

prop_tip_trab_n_remu <- as.data.frame(prop_tip_trab_n_remu)

tab_prop_tip_trab_n_remu <- 
  cbind(
    prop_tip_trab_n_remu,
    ic_prop_tip_trab_n_remu
  ) %>% 
  as.data.frame() %>% 
  rownames_to_column() %>% 
  mutate(
    rowname = 
      stringr::str_remove(
        string = rowname, 
        pattern = "V40121")
  ) %>% 
  rename(
    "Categoria" = "rowname",
    "Proporção" = "mean",
    "Erro padrão" = "SE",
    "Limite inferior" = "5 %",
    "Limite superior" = "95 %"
  ) %>% 
  mutate(
    Categoria = case_when(
      Categoria == "1" ~	"Em ajuda a conta própria ou empregador",
      Categoria == "2" ~	"Em ajuda a empregado ",
      Categoria == "3" ~	"Em ajuda a trabalhador doméstico"
    )
  ) %>% 
  arrange(desc(`Proporção`)) %>% 
  mutate(across(where(is.numeric), ~ round(.x*100, decimais_prop)))


tab_prop_tip_trab_n_remu

# não tem opção doméstica

# 4) Segundo Trabalho nao remunerado -------------------------------------------------------------------

## total ----

# total_trab_n_remu2 <-
#   svytotal(
#     ~V4043,
#     design = subset(base_design_anual,
#                     ocupacao_criativo == "Criativo" &
#                       VD4002 == "1" & V2007 == "Feminino"
#     ),
#     na.rm = TRUE
#   )
# 
# ic_total_trab_n_remu2 <-
#   confint(
#     object = total_trab_n_remu2,
#     level = nivel_confianca
#   )
# 
# total_trab_n_remu2
# ic_total_trab_n_remu2
# 
# total_trab_n_remu2 <- as.data.frame(total_trab_n_remu2)
# 
# tab_total_trab_n_remu2 <-
#   cbind(
#     total_trab_n_remu2,
#     ic_total_trab_n_remu2
#   ) %>%
#   as.data.frame() %>%
#   rownames_to_column() %>%
#   mutate(
#     rowname =
#       stringr::str_remove(
#         string = rowname,
#         pattern = "V4043")
#   ) %>%
#   rename(
#     "Categoria" = "rowname",
#     "Total" = "total",
#     "Erro padrão" = "SE",
#     "Limite inferior" = "5 %",
#     "Limite superior" = "95 %"
#   )
# 
# tab_total_trab_n_remu2

# não tive resultados, pouca amostra

# ANÁLISE -----------------------------------------------------------------

tab_total_condicao_domic_femi
tab_prop_condicao_domic

tab_total_tem_trab_n_remu
tab_prop_tem_trab_n_remu

tab_total_tip_trab_n_remu
tab_prop_tip_trab_n_remu

# SAÍDA -------------------------------------------------------------------
library(openxlsx)

wb <- createWorkbook()

# Lista com nomes das tabelas
tabelas <- c(
  "tab_total_condicao_domic_femi",
  "tab_prop_condicao_domic",
  
  "tab_total_tem_trab_n_remu",
  "tab_prop_tem_trab_n_remu",
  
  "tab_total_tip_trab_n_remu",
  "tab_prop_tip_trab_n_remu"
  )

# Adicionar cada tabela como uma aba
for(tab in tabelas){
  addWorksheet(wb, tab) # criar aba
  writeData(wb, tab, get(tab)) # escrever data.frame na aba
}

caminho_ES <- "2025/significancia_novas_analises/z-saidas-tabelas/significancia_mulheres_outras_info.xlsx"

# Salvar arquivo Excel
saveWorkbook(wb, file = caminho_ES , overwrite = TRUE)


