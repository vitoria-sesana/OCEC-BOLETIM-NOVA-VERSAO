# Gráficos Rendimento
# Responsável: Vitória Nascimento de Jesus Sesana
# Percentual gênero


# filtrando e agrupando ---------------------------------------------------

r3 <- dado[
  CAT_ANO == 2025 &
    CAT_LOCAL == "Espírito Santo" &
    CAT_ATIV_CRIATIVA == "Criativo",
  .(
    soma_amostras = sum(QTD_AMOSTRAS),
    soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
  ),
  by = CAT_SEXO
]


# criando variáveis para o gráfico ----------------------------------------

r3[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais)]
r3[, ymax := cumsum(percent)]
r3[, ymin := c(0, head(ymax, n = -1))]

# grafico com uma barra ---------------------------------------------------

s1_g3 <- 
  ggplot(r3,
         aes(x = 1, 
             y = percent, 
             fill = reorder(CAT_SEXO, percent))
  ) + 
  geom_col(width = 0.6, color = cores$CINZA_ESCURO) +  
  scale_fill_manual(
    values = c(cores$AZUL_CLARO, cores$VERMELHO),
    breaks = c("Masculino", "Feminino")
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 10),  # Percentuais no eixo Y
    expand = c(0, 0),
    position = "right"  # Coloca os labels do eixo Y à direita
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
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
    size = tam_fonte,
    family = fonte_corpo
  ) +
  labs(
    title = "Percentual de pessoas ocupadas por gênero no setor criativo",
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

s1_g3


# saída -------------------------------------------------------------------

ggsave(
  file = "2025/graficos_2025/saidas/g1-ocupacao/s1_g3.svg",
  plot = s1_g3,
  width = largura_grafico,
  height = altura_grafico*0.5
)
