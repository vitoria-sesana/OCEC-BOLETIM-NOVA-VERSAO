# Gráficos Rendimento
# Responsável: Vitória Nascimento de Jesus Sesana
# Cor/raça


# modificando as categorias -----------------------------------------------

dado[, CAT_COR_RACA_2 := data.table::fifelse(
  CAT_COR_RACA %in% c(
    "Amarela",
    "Indígena",
    "Ignorado"
  ),
  "Demais cores/raças*", CAT_COR_RACA
)]


# filtrando e agrupando ---------------------------------------------------

r4 <- dado[CAT_ANO == 2025 & 
             CAT_LOCAL == "Espírito Santo" &
             CAT_ATIV_CRIATIVA == "Criativo",
  .(
    soma_amostras = sum(QTD_AMOSTRAS),
    soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
  ),
  by = CAT_COR_RACA_2
]


# criando variáveis para o gráfico ----------------------------------------

r4[,
   percent :=
     round(soma_ocupados / sum(soma_ocupados) * 100, 
           decimais)]
r4[, 
   label := 
     paste0(CAT_COR_RACA_2, 
            " ", 
            round(percent, decimais), 
            "%")]

r4$CAT_COR_RACA_2 <- 
  factor(
    r4$CAT_COR_RACA_2,
    levels = r4$CAT_COR_RACA_2[order(r4$percent, 
                                     decreasing = TRUE)]
)

# grafico com uma barra ---------------------------------------------------

s1_g4 <- 
  ggplot(
    r4, 
    aes(
      x = 1, 
      y = percent,
      fill = reorder(CAT_COR_RACA_2, percent)
      )) + 
  geom_col(width = 0.6, color = cores$CINZA_ESCURO) +  
  scale_fill_manual(
    values = c(cores$AZUL_ESCURO, cores$AZUL_CLARO, cores$VERDE, cores$VERMELHO),
    breaks = c("Parda ", "Branca", "Preta", "Demais cores/raças*")
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 10),
    expand = c(0, 0),
    position = "right"  
  ) +
  theme_minimal() +
  theme(
    panel.background = element_blank(),
    panel.grid.major.y = element_line(color = "#A8BAC4", size = 0.3),  # Linhas de grade horizontais
    panel.grid.major.x = element_blank(),
    axis.title = element_blank(),
    axis.text.y = element_blank(),
    axis.text.x = element_blank(),  
    axis.ticks.x = element_blank(),  
    legend.position = "bottom", 
    legend.title = element_blank(), 
    legend.text = element_text(family = fonte_corpo, size = 14), 
  ) +
  geom_text(
    aes(
      label = 
        paste0(
          format(
            percent, 
            nsmall = decimais,
            decimal.mark = ","), 
          "%")
    ), 
    position = position_stack(vjust = 0.5),  # Posiciona os rótulos no centro das divisões da barra
    color = "white",
    size = 10, hjust = 0.9,
    family = fonte_corpo
  ) +
  labs(
    title = "Percentual de pessoas ocupadas por cor/raça",
    subtitle = "Espírito Santo - 2025"
  ) +
  theme(
    plot.title = element_text(
      family = fonte_titulo,
      face = "bold",
      size = tam_fonte,
      colour = cores$PRETO
    ),
    plot.subtitle = element_text(
      family = fonte_corpo,
      color = cores$CINZA_ESCURO,
      size = tam_fonte - 2
    )
  ) + 
  coord_flip()  

s1_g4
# saída -------------------------------------------------------------------

ggsave(
  file = "2025/graficos_2025/saidas/g1-ocupacao/s1_g4.svg",
  plot = s1_g4,
  width = largura_grafico,
  height = altura_grafico*0.5
)

