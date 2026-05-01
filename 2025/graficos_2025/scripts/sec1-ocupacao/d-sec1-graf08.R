# Rotina de construção de gráficos

# filtrando e agrupando ---------------------------------------------------

r8 <- dado[QTD_OCUPADOS_NUM_1_3>0,
              .(Total=sum(QTD_OCUPADOS_NUM_1_3),
                Total_Criativos=sum(fifelse(CAT_ATIV_CRIATIVA=="Criativo",
                                        QTD_OCUPADOS_NUM_1_3,0))),
              by=c("CAT_ANO","CAT_LOCAL")]

r8 <- r8 %>% 
  mutate(Total_Criativos = round(Total_Criativos, decimais))


max <- r8[CAT_ANO == 2025,]
max[, color := c(cores$VERMELHO, cores$AZUL_CLARO, cores$AZUL_ESCURO)]
max[, labels :=
      paste0(
        format(
          round(Total_Criativos/Total*100, decimais),
          nsmall= decimais,
          big.mark = ".", 
          decimal.mark = ","), 
        "%")]
max[, y := round(Total_Criativos/Total*100,decimais)]
max

min <- r8[CAT_ANO == 2012,]
min[, color := c(cores$VERMELHO, cores$AZUL_CLARO, cores$AZUL_ESCURO)]
min[, labels := 
      paste0(
        format(
          round(Total_Criativos/Total*100, decimais),
          nsmall= decimais,
          big.mark = ".", 
          decimal.mark = ","), 
        "%")]
min[, y:= round(Total_Criativos/Total*100,decimais)]
min

# criando variáveis para o gráfico ----------------------------------------

line_labels<- data.frame(
  labels = c("Espírito Santo", "Brasil",  "Sudeste"),
  x = c(2012, 2020, 2022),
  y = c(7, 11, 11.8),
  color = c(cores$VERMELHO, cores$AZUL_ESCURO, cores$AZUL_CLARO)
)


# gráfico -----------------------------------------------------------------

s1_g8 <- 
  ggplot(r8, aes(CAT_ANO, Total_Criativos/Total*100)) +
  geom_line(aes(color = CAT_LOCAL), size = 1) +
  geom_point(
    aes(fill = CAT_LOCAL), 
    size = 3, 
    pch = 21, 
    color = cores$OFF_WHITE
  ) +
  scale_color_manual(values = c(cores$AZUL_ESCURO, cores$VERMELHO, cores$AZUL_CLARO)) +
  scale_fill_manual(values = c(cores$AZUL_ESCURO, cores$VERMELHO, cores$AZUL_CLARO)) + 
  theme(legend.position = "none")+ 
  scale_x_continuous(
    limits = c(2011, 2025.8),
    expand = c(0, 0), 
    breaks = 2012:2025
  ) +
  scale_y_continuous(
    limits = c(0, 15),
    breaks = seq(0, 15, by = 2.5), 
    expand = c(0, 0), 
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      suffix = "%"
    ),
    position = "right"
  ) + 
  labs(
    x = "",
    y = "",
    subtitle = "Espírito Santo, Sudeste e Brasil - 2012 a 2025", 
    title = "Evolução do percentual de ocupados no setor criativo por ano"
  )+
  theme_minimal(base_size = tam_fonte) +
  theme(
    panel.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    panel.grid.major.y = element_line(color = cores$CINZA_CLARO, size = 0.3),
    axis.ticks.length.y = unit(0, "mm"), 
    axis.ticks.length.x = unit(5, "mm"),
    axis.line.x.bottom = element_line(color = cores$PRETO),
    axis.text.x = element_text(family = fonte_corpo),
    plot.title = element_text(family = fonte_titulo),
    plot.subtitle = element_text(family = fonte_corpo, colour = cores$CINZA_ESCURO)
  )+ 
  new_scale_color() + 
  geom_shadowtext(
    aes(x, y, label = labels, color = color),
    data = line_labels,
    hjust = 0, 
    bg.colour = cores$OFF_WHITE,
    bg.r = 0.1, 
    family = fonte_corpo,
    size = 4
  ) + 
  geom_shadowtext(
    aes(x = CAT_ANO,
        y = y, label = labels, color = color),
    data = min,
    hjust = 0,
    vjust = -1,
    bg.colour = cores$OFF_WHITE,
    bg.r = 0.1,
    family = fonte_corpo,
    size = 6
  ) +
  geom_shadowtext(
    aes(x = CAT_ANO, y = y,
        label = labels, 
        color = color),
    data = max,
    hjust = 0.6,
    vjust = -1,
    bg.colour = cores$OFF_WHITE,
    bg.r = 0.01,
    family = fonte_corpo,
    size = 6
  ) +
  scale_color_identity()
s1_g8

# saída -------------------------------------------------------------------

ggsave(file = "2025/graficos_2025/saidas/g1-ocupacao/s1_g8.svg",
       plot = s1_g8, 
       width = largura_grafico, 
       height = altura_grafico)
