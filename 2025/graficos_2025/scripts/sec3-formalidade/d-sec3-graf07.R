# Gráficos Rendimento
# Responsável: Victor Nunes Toscano

# tabela do gráfico -------------------------------------------------------

dado[, CAT_POSICAO_OCUPACAO_AGREG := fifelse(
  CAT_POSICAO_OCUPACAO %in% c(
    "Empregado no setor público",
    "Trabalhador familiar auxiliar"
  ),
  "Demais posições*",
  CAT_POSICAO_OCUPACAO
)]

dado[, NUM_PESSOAS_23 := data.table::fcase(
  CAT_TRAB_FORMAL %in% c(
    "Informal",
    "Formal"
  ) & CAT_POSICAO_OCUPACAO_AGREG %in% c(
    "Empregado no setor privado",
    "Conta-própria",
    "Empregador",
    "Demais posições*",
    "Trabalhador doméstico"
  ),
  QTD_PESSOAS,
  default = 0
)]

tab_z7 <- dado[
  CAT_ANO == 2025 &
    CAT_ATIV_CRIATIVA == "Criativo" &
    CAT_CONDICAO_OCUPACAO == "Ocupados" &
    CAT_LOCAL == "Espírito Santo",
  .(
    # TX = 
    QTD_PESSOAS = sum(NUM_PESSOAS_23)
  ),
  by = c("CAT_POSICAO_OCUPACAO_AGREG", "CAT_TRAB_FORMAL")
]

# Calcular o total de pessoas por grupo racial
tab_z7[, TOTAL_PESSOAS := sum(QTD_PESSOAS), by = CAT_POSICAO_OCUPACAO_AGREG]

# Calcular a taxa (proporção) para cada categoria
tab_z7[, TAXA := round((QTD_PESSOAS / TOTAL_PESSOAS)* 100, decimais)]

tab_z7[, 
       CAT_POSICAO_OCUPACAO_AGREG := 
         reorder(CAT_POSICAO_OCUPACAO_AGREG , 
         ifelse(CAT_TRAB_FORMAL == "Formal", TAXA, NA), 
         na.rm = TRUE)]

tab_z7[, CAT_TRAB_FORMAL := 
         factor(CAT_TRAB_FORMAL, 
                levels = c("Informal", "Formal"))]


# construindo o grafico ---------------------------------------------------

s3_g7 <-
  ggplot(tab_z7, aes(x = TAXA, 
                   y = CAT_POSICAO_OCUPACAO_AGREG  , fill = CAT_TRAB_FORMAL)
  ) + # Reordena as categorias de acordo com percent
  geom_col(width = 0.6, color = cores$CINZA_ESCURO) + 
  scale_fill_manual(
    values = c(cores$AZUL_ESCURO, cores$CINZA_ESCURO),
    breaks = c("Formal", "Informal")
  ) +
  scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 10),  # Percentuais no eixo Y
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
          "%"),
      hjust = ifelse(CAT_POSICAO_OCUPACAO_AGREG == "Demais posições", 0.1, 0.5)  
    ),  
    position = position_stack(vjust = 0.5),  # Mantém os rótulos no centro da barra
    color = "white",
    size = 5,
    family = fonte_corpo
  ) +
  labs(
    title = "Taxa de formalidade e informalidade no setor criativo - %",
    subtitle = "Espírito Santo - posição de ocupação - 2025"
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

s3_g7
# saida -------------------------------------------------------------------

ggsave(
  file = "2025/graficos_2025/saidas/g3-formalidade/s3_g7.svg",
  plot = s3_g7,
  width = largura_grafico,
  height = altura_grafico
)

