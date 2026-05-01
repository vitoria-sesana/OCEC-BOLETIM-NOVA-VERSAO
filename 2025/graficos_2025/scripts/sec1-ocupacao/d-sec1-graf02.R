# Gráficos Rendimento
# Responsável: Vitória Nascimento de Jesus Sesana 
# Principais segmentos de atividade em relação ao percentual de pessoas ocupadas

# categorizando -----------------------------------------------------------

dado = dado[, seg_ativ := data.table::fcase(
  CAT_SEGMENTO_ATIV %in% c("Design",
                           "Publicidade"), 
  "Criações funcionais",
  CAT_SEGMENTO_ATIV %in% c("Teatro",
                           "Artesanato",
                           "Música",
                           "Festas e celebrações"),
  "Cultura",
  CAT_SEGMENTO_ATIV %in% c("Gastronomia"),
  "Gastronomia",
  CAT_SEGMENTO_ATIV %in% c("TIC",
                           "P&D"),
  "Tecnologia",
  CAT_SEGMENTO_ATIV %in% c("Patrimônio e Artes",
                           "Audiovisual",
                           "Editorial"),
  "Demais atividades*",
  CAT_SEGMENTO_ATIV == "","",
  default = ""
)]


# filtrando e agrupando ---------------------------------------------------

r2 <- dado[seg_ativ != "" & CAT_ANO == 2025 & CAT_LOCAL == "Espírito Santo", 
           .(soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3),
             soma_amostras = sum(QTD_AMOSTRAS)), 
           by = seg_ativ]

r2 %>% View
# criando variáveis para o gráfico ----------------------------------------

cores_treemap_r2 <- 
  c(    "#285c74",
    "#09384e",
    "#aec2cb",
    '#5e8597',
    "#ffffff")

r2[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais)]
r2[, label := paste0(seg_ativ, " ",round(percent, decimais), "%")]
r2[, cores_treemap := cores_treemap_r2]



# gráfico tree map --------------------------------------------------------

s1_g2 <- ggplot(
  r2,
  aes(
    area = percent , 
    fill = percent ,
    label = paste0(seg_ativ," ", format(
      percent, 
      nsmall = decimais,
      decimal.mark = ","), 
      "%")
  )
) +
  geom_treemap(
    start = "topleft",
    size = 5,
    colour = cores$OFF_WHITE,
    layout = "srow"
  ) +
  geom_treemap_text(
    colour = cores$OFF_WHITE,
    start = "topleft",
    place = "center",
    layout = "srow",
    size = 16) +
  theme(
    legend.position = "none"
  ) +   
  scale_fill_gradient2(
    high = "#09384e",
    mid = "#285c74",
    low = cores$AZUL_ESCURO,
    midpoint = 1
  )

s1_g2

# saída -------------------------------------------------------------------

ggsave(
  file = "2025/graficos_2025/saidas/g1-ocupacao/s1_g2.svg",
  plot = s1_g2,
  width = largura_grafico,
  height = altura_grafico
)

