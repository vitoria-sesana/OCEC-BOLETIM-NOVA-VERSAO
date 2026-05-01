# Gráficos Rendimento
# Responsável: Victor Nunes Toscano

# agrupando segmentos criativos -------------------------------------------

dado[, CAT_SEG_ATIV_AGRUP := data.table::fcase(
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
  default = "Demais atividades*"
)]


# tabela do gráfico -------------------------------------------------------

tab_v03 <- dado[
  CAT_ANO == 2025 &
    CAT_ATIV_CRIATIVA == "Criativo" &
    CAT_LOCAL == "Espírito Santo",
  .(
    REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10),
    QTD_PESSOAS = sum(QTD_DEN_9_10),
    QTD_AMOSTRAS = sum(QTD_AMOSTRAS)
  ),
  by = c("CAT_SEG_ATIV_AGRUP")
][order(-REND_HAB_REAL)]


tab_v03[, monetario := paste("R$",
                             format(round(REND_HAB_REAL, decimais),
                                    big.mark = ".", 
                                    decimal.mark = ",",
                                    nsmall = decimais))]

# construindo o grafico ---------------------------------------------------

s2_g3 <- 
  ggplot(tab_v03) +
  geom_col(aes(REND_HAB_REAL, reorder(CAT_SEG_ATIV_AGRUP, REND_HAB_REAL)),
    fill = cores$AZUL_ESCURO,
    width = 0.6
  ) +
  scale_x_continuous(
    limits = c(0, 9000),
    breaks = seq(0, 8000, by = 1000),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "R$ "
    ),
    expand = c(0.02, 0), 
    position = "top" 
  ) +
  scale_y_discrete(
    expand = expansion(add = c(0, 0.5))
    ) +
  theme(
    panel.background = element_rect(fill = "white"),
    panel.grid.major.x = element_line(color = "#A8BAC4", size = 0.3),
    axis.ticks.length = unit(0, "mm"),
    axis.title = element_blank(),
    axis.line.y.left = element_blank(),
    axis.text.y = element_blank(),
    axis.text.x = element_text(family = fonte_corpo, size = 16)
  ) +
  geom_shadowtext(
    # data = subset(tab_v07, REND_HAB_REAL < 2000),
    aes(REND_HAB_REAL, y = CAT_SEG_ATIV_AGRUP, label = monetario),
    hjust = 0,
    nudge_x = 0.3,
    colour = cores$AZUL_ESCURO,
    bg.colour = "white",
    bg.r = 0.1,
    family = fonte_corpo,
    size = 5
  ) +
  geom_shadowtext(
    data = tab_v03,
    aes(0, y = CAT_SEG_ATIV_AGRUP, label = CAT_SEG_ATIV_AGRUP),
    hjust = 0,
    nudge_x = 0.3,
    colour = "white",
    bg.colour = cores$AZUL_ESCURO,
    bg.r = 0,
    family = fonte_corpo,
    size = 5
  ) +
  labs(
    title = "Rendimento habitual real médio - R$",
    subtitle = "Espírito Santo - Segmentos criativos - 2025"
  ) +
  theme(
    plot.title = element_text(
      family = fonte_titulo,
      size = 20
    ),
    plot.subtitle = element_text(
      family = fonte_corpo,
      size = 18
    )
  )

s2_g3
# saída -------------------------------------------------------------------

ggsave(
  file = "2025/graficos_2025/saidas/g2-rendimento/s2_g3.svg",
  plot = s2_g3,
  width = largura_grafico,
  height = altura_grafico
)
