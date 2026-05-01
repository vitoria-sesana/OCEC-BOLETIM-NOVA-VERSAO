# Gráficos Rendimento
# Responsável: Victor Nunes Toscano

# tabela do gráfico -------------------------------------------------------

# dado[, CAT_FX_ETARIA_AGRUP := fifelse(
#   CAT_FX_ETARIA %in% c(
#     "14 Anos",
#     "15 a 17 Anos"
#   ),
#   "14 a 17 Anos",
#   CAT_FX_ETARIA
# )]

dado[, CAT_FX_ETARIA_AGRUP := fcase(
  CAT_FX_ETARIA %in% c("14 Anos",
                       "15 a 17 Anos",
                       "18 a 24 Anos",
                       "25 a 29 Anos"), 
  "Jovens",
  CAT_FX_ETARIA %in% c("30 a 39 Anos", 
                       "40 a 49 Anos", 
                       "50 a 64 Anos"), 
  "Adultos",
  CAT_FX_ETARIA %in% c("65 Anos ou mais"), 
  "Idosos",
  default = ""
)]


tab_v06 <- dado[
  CAT_ANO == 2025 &
    CAT_ATIV_CRIATIVA == "Criativo" &
    CAT_LOCAL == "Espírito Santo",
  .(
    REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10),
    QTD_PESSOAS = sum(QTD_DEN_9_10),
    QTD_AMOSTRAS = sum(QTD_AMOSTRAS)
  ),
  by = c("CAT_FX_ETARIA_AGRUP")
]


tab_v06[, monetario := paste("R$", format(round(REND_HAB_REAL, decimais),
                                          big.mark = ".", 
                                          decimal.mark = ",", 
                                          nsmall = decimais))]

tab_v06[, 
        CAT_FX_ETARIA_AGRUP :=
          factor(CAT_FX_ETARIA_AGRUP, levels = c("Jovens",
                                        "Adultos",
                                        "Idosos"))]

## construindo o grafico ---------------------------------------------------
# 
# s2_g6 <-
#   ggplot(tab_v06) +
#   geom_col(aes(CAT_FX_ETARIA_AGRUP, REND_HAB_REAL),
#     fill = cores$AZUL_ESCURO, width = 0.8
#   ) +
#   # theme_ipsum_es(base_size = 12) +
#   scale_y_continuous(
#     limits = c(0, 4500),
#     breaks = seq(0, 4500, by = 1000),
#     labels = scales::label_number(
#       big.mark = ".",
#       decimal.mark = ",",
#       prefix = "R$ "
#     ),
#   ) +
#   labs(
#     title = "Rendimento habitual real médio - R$",
#     subtitle = "Espírito Santo - Faixa etária - 2025",
#     x = "",
#     y = ""
#   ) +
#     geom_shadowtext(
#     # data = subset(tab_v07, REND_HAB_REAL < 2000),
#     aes(CAT_FX_ETARIA_AGRUP , y = REND_HAB_REAL , label = monetario),
#     colour = cores$AZUL_ESCURO, vjust = -1,
#     bg.colour = "white",
#     bg.r = 0.1,
#     family = fonte_corpo,
#     size = 4
#   ) +
#   theme(
#     panel.background = element_blank(),
#     panel.grid.major.y = element_blank(),
#     panel.grid.major.x = element_blank(),
#     panel.grid.minor.y = element_blank(),
#     plot.title = element_text(
#       family = fonte_titulo,
#       size = 22,
#       hjust = 0
#     ),
#     plot.subtitle = element_text(
#       family = fonte_corpo,
#       size = 20,
#       hjust = 0
#     ),
#     plot.title.position = "plot",
#     axis.text.x = element_text(size = 12, angle = 45, hjust = 1),
#     axis.text.y = element_text(size = 12) 
#   )

s2_g6 <-
  ggplot(tab_v06) +
  geom_col(aes(REND_HAB_REAL, CAT_FX_ETARIA_AGRUP),
           fill = cores$AZUL_ESCURO, width = 0.6
  ) +
  scale_x_continuous(
    limits = c(0, 9000),
    breaks = seq(0, 9000, by = 1000),
    expand = c(0.02, 0), 
    position = "top",
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "R$ "
    )
  ) +
  scale_y_discrete(expand = expansion(add = c(0, 0.5))) +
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
    # data = subset(tab_v08, REND_HAB_REAL < 3000),
    aes(REND_HAB_REAL, y = CAT_FX_ETARIA_AGRUP , label = monetario),
    hjust = 0,
    nudge_x = 0.3,
    colour = cores$AZUL_ESCURO,
    bg.colour = "white",
    bg.r = 0.1,
    family = fonte_corpo,
    size = 5
  ) +
  geom_text(
    # data = subset(tab_v08, REND_HAB_REAL >= 3000),
    aes(0, y = CAT_FX_ETARIA_AGRUP ,
        label = CAT_FX_ETARIA_AGRUP ),
    hjust = 0,
    nudge_x = 0.3,
    colour = "white",
    family = fonte_corpo,
    size = 5
  ) +
  labs(
    title = "Rendimento habitual real médio - R$",
    subtitle = "Espírito Santo - Faixa etária - 2025"
  ) +
  theme(
    plot.title = element_text(
      family = fonte_titulo,
      size = 22
    ),
    plot.subtitle = element_text(
      family = fonte_corpo,
      size = 20
    )
  )

s2_g6

# saída -------------------------------------------------------------------

ggsave(
  file = "2025/graficos_2025/saidas/g2-rendimento/s2_g6.svg",
  plot = s2_g6,
  width = largura_grafico,
  height = altura_grafico
)


