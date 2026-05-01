# Gráficos Informalidade
# Responsável: Victor Nunes Toscano

# tabela do gráfico -------------------------------------------------------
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


dado[, NUM_PESSOAS_18 := data.table::fcase(
  CAT_TRAB_FORMAL %in% c(
    "Informal",
    "Formal"
  ) & CAT_SEG_ATIV_AGRUP %in% c(
    "Criações funcionais",
    "Cultura",
    "Mídia",
    "Gastronomia",
    "Tecnologia",
    "Patrimônio e Artes",
    "Demais atividades*"
  ),
  QTD_PESSOAS,
  default = 0
)]

tab_z2 <- dado[
  CAT_ANO == 2025 &
    CAT_ATIV_CRIATIVA == "Criativo" &
    CAT_LOCAL == "Espírito Santo",
  .(
    QTD_PESSOAS = sum(NUM_PESSOAS_18)
  ),
  by = c("CAT_SEG_ATIV_AGRUP", "CAT_TRAB_FORMAL")
]

# Calcular o total de pessoas por grupo racial
tab_z2[, TOTAL_PESSOAS := sum(QTD_PESSOAS), by = CAT_SEG_ATIV_AGRUP]

# Calcular a taxa (proporção) para cada categoria
tab_z2[, TAXA := round((QTD_PESSOAS / TOTAL_PESSOAS)* 100, decimais)]

tab_z2[, CAT_SEG_ATIV_AGRUP := reorder(CAT_SEG_ATIV_AGRUP, 
                                       ifelse(CAT_TRAB_FORMAL == "Formal", TAXA, NA), 
                                       na.rm = TRUE)]

tab_z2[, CAT_TRAB_FORMAL := 
         factor(CAT_TRAB_FORMAL, 
                levels = c("Informal", "Formal"))]

# construindo o gráfico ---------------------------------------------------
s3_g2 <- 
  ggplot(tab_z2, aes(x = TAXA, 
                     y = CAT_SEG_ATIV_AGRUP, fill = CAT_TRAB_FORMAL)
  ) + 
  geom_col(width = 0.6, color = cores$CINZA_ESCURO) + 
  scale_fill_manual(
    values = c(cores$AZUL_ESCURO, cores$CINZA_ESCURO),
    breaks = c("Formal", "Informal")
  ) +
  scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 10),  
    expand = c(0, 0),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      suffix = "%"
    )
  ) +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text.y = element_text(family = fonte_corpo, colour = cores$PRETO),
    axis.text.x = element_text(family = fonte_corpo, colour = cores$PRETO), 
    axis.ticks.x = element_blank(),  
    legend.title = element_blank(), 
    legend.text = element_text(family = fonte_corpo, size = 14), 
  ) +
  geom_text(
    aes(
      label = 
        paste0(
          format(
            TAXA, 
            nsmall = decimais,
            decimal.mark = ","), 
          "%")
    ), 
    position = position_stack(vjust = 0.5),  
    color = "white",
    size = 5,
    family = fonte_corpo
  ) +
  labs(
    title = "Taxa de formalidade e informalidade dos ocupados no setor criativo - %",
    subtitle = "Espírito Santo - 2025"
  ) +
  theme(
    plot.title = element_text(
      family = fonte_titulo,
      size = tam_fonte,
      colour = cores$PRETO
    ),
    plot.subtitle = element_text(
      family = fonte_corpo,
      color = cores$PRETO,
      size = tam_fonte - 2
    )
  )

s3_g2

# saida -------------------------------------------------------------------

ggsave(
  file = "2025/graficos_2025/saidas/g3-formalidade/s3_g2.svg",
  plot = s3_g2,
  width = largura_grafico,
  height = altura_grafico
)


