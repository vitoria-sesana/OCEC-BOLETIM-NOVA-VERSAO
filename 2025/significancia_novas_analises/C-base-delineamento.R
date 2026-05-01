# peso trimestral ---------------------------------------------------------

# base_design_trimestral <-
#   PNADcIBGE::pnadc_design(
#     as_tibble(base_final_tratada)
#   )
#  

# peso anual --------------------------------------------------------------

base_final_tratada$peso_anual <- base_final_tratada$V1028 / 4

base_design_anual <- svydesign(
  ids = ~UPA,
  strata = ~Estrato,
  weights = ~peso_anual,
  data = base_final_tratada,
  nest = TRUE
)
