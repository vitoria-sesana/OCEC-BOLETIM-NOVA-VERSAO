# Gráficos Informalidade
# Responsável: Victor Nunes Toscano

# tabela do gráfico -------------------------------------------------------

tab_z1 <- dado[
  QTD_OCUPADOS_NUM_1_3 > 0 &
    CAT_ATIV_CRIATIVA == "Criativo",
  .(Percentual_Informal = sum(QTD_PESSOAS_INFORMAL) / sum(QTD_OCUPADOS_NUM_1_3) * 100),
  by = c("CAT_ANO", "CAT_LOCAL")
]

tab_z1[, 
       percent_txt := paste0(round(Percentual_Informal,
                                   decimais), "%")]

tab_z1[, percent_txt := 
      paste0(
        format(
          round(Percentual_Informal, decimais),
          nsmall= decimais,
          big.mark = ".", 
          decimal.mark = ","), 
        "%")]


max <- tab_z1[CAT_ANO == 2025,]
max[, color := 
      c(cores$VERMELHO, 
      cores$AZUL_CLARO, 
      cores$AZUL_ESCURO)]

min <- tab_z1[CAT_ANO == 2012,]
min[, color :=
      c(cores$VERMELHO,
        cores$AZUL_CLARO,
        cores$AZUL_ESCURO)]

max
min
# variáveis do grafico -----------------------------------------------------

line_labels <- data.frame(
  labels = c("Espírito Santo", "Brasil","Sudeste"),
  x = c(2012, 2018, 2014),
  y = c(38.7, 49.5, 28),
  color = c(cores$VERMELHO, cores$AZUL_ESCURO, cores$AZUL_CLARO)
)

tab_z1[CAT_ANO == 2012,]
# construindo o gráfico ---------------------------------------------------

s3_g1 <- 
ggplot(tab_z1, aes(CAT_ANO, Percentual_Informal)) +
  geom_line(aes(color = CAT_LOCAL), size = 1) +
  geom_point(
    aes(fill = CAT_LOCAL),
    size = 5,
    pch = 21, 
    color = "white",
    stroke = 1 
  ) +
  scale_color_manual(values =  c(cores$AZUL_ESCURO, cores$VERMELHO, cores$AZUL_CLARO)) +
  scale_fill_manual(values =  c(cores$AZUL_ESCURO, cores$VERMELHO, cores$AZUL_CLARO)) +
  scale_x_continuous(
    limits = c(2010, 2025.8),
    expand = c(0, 0), 
    breaks = c(2012, 2014, 2016, 2018, 2020, 2022, 2025)
  ) +
  scale_y_continuous(
    limits = c(0, 60),
    breaks = seq(0, 60, by = 10),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      suffix = "%"
    ),
    expand = c(0, 0), 
    position = "right"
  ) +
  theme(
    legend.position = "none",
    panel.background = element_rect(fill = "white"),
    panel.grid = element_blank(),
    panel.grid.major.y = element_line(color = "#A8BAC4", size = 0.3),
    axis.ticks.length.y = unit(0, "mm"),
    axis.ticks.length.x = unit(5, "mm"),
    axis.title = element_blank(),
    axis.line.x.bottom = element_line(color = "black"),
    axis.text.y = element_text(family = fonte_corpo),
    axis.text.x = element_text(family = fonte_corpo, size = tam_fonte),
    plot.title = element_markdown(
      family = fonte_titulo,
      size = 16
    )
  ) +
  new_scale_color() +
  geom_shadowtext(
    aes(x, y, label = labels, color = color),
    data = line_labels, vjust = 0.9,
    hjust = 0.7, # Align to the left
    bg.colour = "white", # Shadow color (or background color)
    bg.r = 0.1, # Radius of the background. The higher the value the bigger the shadow.
    family = fonte_corpo,
    size = 4.5
  ) +
  scale_color_identity() +
  labs(
    title = "**Regiões selecionadas,** % informalidade no setor criativo",
  ) +
  geom_shadowtext(
    aes(x = CAT_ANO, 
        y = ifelse(CAT_LOCAL == "Sudeste", 
                   Percentual_Informal - 5,
                   Percentual_Informal), 
        label = percent_txt, color = color),
    data = min,
    hjust = 1.1,
    vjust = -1,
    bg.colour = "white",
    bg.r = 0.1,
    family = fonte_corpo,
    size = 4
  ) +
  geom_shadowtext(
    aes(x = CAT_ANO, 
        y = ifelse(CAT_LOCAL == "Espírito Santo", 
                   Percentual_Informal - 4,
                   Percentual_Informal), 
        label = percent_txt, color = color),
    data = max,
    hjust = 0.6,
    vjust = -2,
    bg.colour = "white",
    bg.r = 0.1,
    family = fonte_corpo,
    size = 3.8
  ) 

s3_g1

# saída -------------------------------------------------------------------

ggsave(
  file = "2025/graficos_2025/saidas/g3-formalidade/s3_g1.svg",
  plot = s3_g1,
  width = largura_grafico,
  height = altura_grafico
)

