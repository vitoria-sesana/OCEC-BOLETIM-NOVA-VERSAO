# Gráficos Rendimento
# Responsável: Victor Nunes Toscano

# filtrando e agrupando ---------------------------------------------------

tab_v02 <- dado[
  CAT_CONDICAO_OCUPACAO == "Ocupados" &
    CAT_LOCAL == "Espírito Santo",
  .(REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10)),
  by = c("CAT_ANO", "CAT_LOCAL", "CAT_ATIV_CRIATIVA")
][order(CAT_LOCAL, CAT_ATIV_CRIATIVA, CAT_ANO)]

# Rótulos das linhas

line_labels <- data.frame(
  labels = c("Criativo", "Não criativo"),
  x = c(2015, 2015),
  y = c(2350, 3100),
  color = c(cores$AZUL_ESCURO, cores$AZUL_CLARO)
)

tab_v02[, monetario := paste("R$", 
                             format(round(REND_HAB_REAL, decimais), 
                                    big.mark = ".", 
                                    decimal.mark = ",",
                                    nsmall = decimais))]


max <- tab_v02[CAT_ANO == 2025,]
max[, color := c(cores$AZUL_ESCURO, cores$AZUL_CLARO)]

min <- tab_v02[CAT_ANO == 2012,]
min[, color := c(cores$AZUL_ESCURO, cores$AZUL_CLARO)]

# construindo o grafico ---------------------------------------------------

s2_g2 <-
ggplot(tab_v02, aes(CAT_ANO, REND_HAB_REAL)) +
  geom_line(aes(color = CAT_ATIV_CRIATIVA), size = 1) +
  geom_point(
    aes(fill = CAT_ATIV_CRIATIVA),
    size = 5,
    pch = 21,
    color = "white",
    stroke = 1
  ) +
  scale_color_manual(values = c(cores$AZUL_ESCURO, cores$AZUL_CLARO)) +
  scale_fill_manual(values = c(cores$AZUL_ESCURO, cores$AZUL_CLARO)) +
  theme(legend.position = "none") +
  scale_x_continuous(
    limits = c(2010.5, 2025.8),
    expand = c(0, 0), 
    breaks = c(2012, 2014, 2016, 2018, 2020, 2022, 2025)
  ) +
  scale_y_continuous(
    limits = c(0, 4500),
    breaks = seq(0, 4500, by = 500),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "R$ "
    ),
    expand = c(0, 0),
    position = "right"
  ) +
  theme(
    panel.background = element_blank(),
    panel.grid = element_blank(),
    panel.grid.major.y = element_line(color = cores$CINZA_CLARO),
    axis.ticks.length.y = unit(0, "mm"),
    axis.ticks.length.x = unit(5, "mm"),
    axis.title = element_blank(),
    axis.line.x.bottom = element_line(color = "black"),
    axis.text.y =element_text(family = fonte_corpo, size = 16),
    axis.text.x = element_text(family = fonte_corpo, size = 16)
  ) +
  new_scale_color() +
  geom_shadowtext(
    aes(x, y, label = labels, color = color),
    data = line_labels,
    hjust = 0, 
    bg.colour = "white", 
    bg.r = 0.1, 
    family = fonte_corpo,
    size = 5
  ) +
  scale_color_identity() +
  labs(
    title = "**Espírito Santo,** rendimento habitual real (R$)",
  ) +
  theme(
    plot.title = element_markdown(
      family = fonte_titulo,
      size = 18
    )
  ) +
  geom_shadowtext(
    aes(x = CAT_ANO, 
        y = fifelse(CAT_ATIV_CRIATIVA == "Não Criativo", 
                    REND_HAB_REAL+100, REND_HAB_REAL - 500),
        label = monetario,
        color = color),
    data = min,
    hjust = 0.9,
    vjust = -1,
    bg.colour = "white",
    bg.r = 0.1,
    family = fonte_corpo,
    size = 4
  ) +
  geom_shadowtext(
    aes(x = CAT_ANO, 
        y = fifelse(CAT_ATIV_CRIATIVA == "Não Criativo", 
                    REND_HAB_REAL-340, REND_HAB_REAL + 200),
        label = monetario,
        color = color),
    data = max,
    hjust = 0.6,
    vjust = -1,
    bg.colour = "white",
    bg.r = 0.1,
    family = fonte_corpo,
    size = 3.8
  ) 

s2_g2
# saída -------------------------------------------------------------------

ggsave(
  file = "2025/graficos_2025/saidas/g2-rendimento/s2_g2.svg",
  plot = s2_g2,
  width = largura_grafico,
  height = altura_grafico
)


