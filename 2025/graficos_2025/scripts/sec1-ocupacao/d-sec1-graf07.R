# Gráficos Rendimento
# Responsável: Vitória Nascimento de Jesus Sesana
# Categoria de ocupação


# categorizando -----------------------------------------------------------

dado[, CAT_POSICAO_OCUPACAO_2 := data.table::fifelse(
  CAT_POSICAO_OCUPACAO %in% c(
    "Trabalhador familiar auxiliar",
    "Empregado no setor público"
  ),
  "Demais posições*", CAT_POSICAO_OCUPACAO
)]


# filtrando e agrupando ---------------------------------------------------

r7 <- dado[
  CAT_ANO == 2025 &
    CAT_LOCAL == "Espírito Santo" &
    CAT_ATIV_CRIATIVA == "Criativo",
  .(
    soma_amostras = sum(QTD_AMOSTRAS),
    soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
  ),
  by = CAT_POSICAO_OCUPACAO_2
]


# criando variáveis para o gráfico ----------------------------------------

cores_treemap_r7 <-
  c(
    "#09384e",
    "#5e8597",
    "#285c74",
    "#aec2cb"
  )

r7[, CAT_POSICAO_OCUPACAO_2  := 
     stringr::str_replace(CAT_POSICAO_OCUPACAO_2, "Demais posições*", "Demais\nposições*")]
r7[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais)]
r7[, label := paste0(CAT_POSICAO_OCUPACAO_2, "\n", round(percent, decimais), "%")]
r7[, cores_treemap := cores_treemap_r7]


# gráfico -----------------------------------------------------------------

s1_g7 <-
ggplot(
  r7,
  aes(
    area = percent , 
    fill = percent ,
    label = paste0(CAT_POSICAO_OCUPACAO_2," ", format(
      percent, 
      nsmall = decimais,
      decimal.mark = ","), 
      "%")
    )
) +
  geom_treemap(
    start = "topleft",
    size = 5,colour = cores$OFF_WHITE
  ) +
  geom_treemap_text(
    colour = cores$OFF_WHITE,
    start = "topleft",
    place = "center",
    size = 17) +
  theme(
    legend.position = "none"
   ) +
  scale_fill_gradient2(
    high = "#09384e",
    mid = "#285c74",
    low = cores$AZUL_ESCURO,
    midpoint = 1
  )

s1_g7

# saída -------------------------------------------------------------------

ggsave(
  file = "2025/graficos_2025/saidas/g1-ocupacao/s1_g7.svg",
  plot = s1_g7,
  width = largura_grafico,
  height = altura_grafico
)
