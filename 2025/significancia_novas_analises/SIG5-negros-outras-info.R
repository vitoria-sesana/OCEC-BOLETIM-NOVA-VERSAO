# 1) Condicção domiciliar -------------------------------------------------------------------

## total ----

total_condicao_domic_raca <- 
  svytotal(
    ~ VD2002,
    design = subset(base_design_anual, 
                    ocupacao_criativo == "Criativo" &
                      VD4002 == "1" & 
                      V2010_agrupada == "Negros"
    ),
    na.rm = TRUE
  )

ic_total_condicao_domic_raca<-
  confint(
    object = total_condicao_domic_raca, 
    level = nivel_confianca
  )

total_condicao_domic_raca 
ic_total_condicao_domic_raca

total_condicao_domic_raca <- as.data.frame(total_condicao_domic_raca)

tab_total_condicao_domic_raca <- 
  cbind(
    total_condicao_domic_raca,
    ic_total_condicao_domic_raca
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
  arrange(desc(Total))

## prop -----

prop_condicao_domic_raca <- 
  svymean(
    ~ VD2002,
    design = subset(base_design_anual, 
                    ocupacao_criativo == "Criativo" &
                      VD4002 == "1" & 
                      V2010_agrupada == "Negros"
    ),
    na.rm = TRUE
  )

ic_prop_condicao_domic_raca<-
  confint(
    object = prop_condicao_domic_raca, 
    level = nivel_confianca
  )

prop_condicao_domic_raca 
ic_prop_condicao_domic_raca

prop_condicao_domic_raca <- as.data.frame(prop_condicao_domic_raca)

tab_prop_condicao_domic_raca <- 
  cbind(
    prop_condicao_domic_raca,
    ic_prop_condicao_domic_raca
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
  arrange(desc(`Proporção`))

tab_prop_condicao_domic_raca


# ANÁLISES ----------------------------------------------------------------

tab_total_condicao_domic_raca
tab_prop_condicao_domic_raca

# SAÍDA -------------------------------------------------------------------
library(openxlsx)

wb <- createWorkbook()

# Lista com nomes das tabelas
tabelas <- c(
  "tab_total_condicao_domic_raca",
  "tab_prop_condicao_domic_raca"
)

# Adicionar cada tabela como uma aba
for(tab in tabelas){
  addWorksheet(wb, tab) # criar aba
  writeData(wb, tab, get(tab)) # escrever data.frame na aba
}

caminho_ES <- "2025/significancia_novas_analises/z-saidas-tabelas/significancia_negros_outras_info.xlsx"

# Salvar arquivo Excel
saveWorkbook(wb, file = caminho_ES , overwrite = TRUE)

