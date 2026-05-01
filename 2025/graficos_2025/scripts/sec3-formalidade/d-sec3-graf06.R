# Gráficos Informalidade
# Responsável: Victor Nunes Toscano

# tabela do gráfico -------------------------------------------------------

dado[, NUM_PESSOAS_22 := data.table::fcase(
  CAT_TRAB_FORMAL %in% c(
    "Informal",
    "Formal"
  ) & CAT_INSTRUCAO %in% c(
    "Sem instrução",
    "Fundamental Incompleto",
    "Fundamental Completo",
    "Médio Incompleto",
    "Médio Completo",
    "Superior Incompleto",
    "Superior Completo"
  ),
  QTD_PESSOAS,
  default = 0
)]

tab_z6 <- dado[
  CAT_ANO == 2025 &
    CAT_ATIV_CRIATIVA == "Criativo" &
    CAT_LOCAL == "Espírito Santo",
  .(
    QTD_PESSOAS = sum(NUM_PESSOAS_22)
  ),
  by = c("CAT_INSTRUCAO", "CAT_TRAB_FORMAL")
]

# Calcular o total de pessoas por grupo racial
tab_z6[, TOTAL_PESSOAS := sum(QTD_PESSOAS), by = CAT_INSTRUCAO]

# Calcular a taxa (proporção) para cada categoria
tab_z6[, TAXA := round((QTD_PESSOAS / TOTAL_PESSOAS)* 100, decimais)]

ordem_desejada <- c("Sem instrução", 
                    "Fundamental Incompleto",
                    "Fundamental Completo",
                    "Médio Incompleto",
                    "Médio Completo",  
                    "Superior Incompleto",  
                    "Superior Completo")

tab_z6[, CAT_INSTRUCAO := factor(CAT_INSTRUCAO, 
                                       levels = ordem_desejada)]


tab_z6[, CAT_TRAB_FORMAL := 
         factor(CAT_TRAB_FORMAL, 
                levels = c("Informal", "Formal"))]

# construindo o grafico ---------------------------------------------------

s3_g6 <- 
  ggplot(tab_z6, aes(x = TAXA, 
                   y = CAT_INSTRUCAO , fill = CAT_TRAB_FORMAL)
) + # Reordena as categorias de acordo com percent
  geom_col(width = 0.6, color = cores$CINZA_ESCURO) + 
  scale_fill_manual(
    values = c(cores$AZUL_ESCURO, cores$CINZA_ESCURO),
    breaks = c("Formal", "Informal")
  ) +
  scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 10),  # Percentuais no eixo Y
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      suffix = "%"
    ),
    expand = c(0, 0)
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
      
    ),  # Adiciona rótulos com os percentuais
    position = position_stack(vjust = 0.5),  # Posiciona os rótulos no centro das divisões da barra
    color = "white",
    size = 5,
    family = fonte_corpo
  ) +
  labs(
    title = "Taxa de formalidade e informalidade no setor criativo - %",
    subtitle = "Espírito Santo - grau de instrução - 2025"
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

s3_g6
# saida -------------------------------------------------------------------

ggsave(
  file = "2025/graficos_2025/saidas/g3-formalidade/s3_g6.svg",
  plot = s3_g6,
  width = largura_grafico,
  height = altura_grafico
)

