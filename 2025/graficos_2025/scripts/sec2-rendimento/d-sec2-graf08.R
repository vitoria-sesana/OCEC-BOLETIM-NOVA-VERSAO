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

tab_v08 <- dado[
  CAT_ANO == 2025 &
    CAT_ATIV_CRIATIVA == "Criativo" &
    CAT_LOCAL == "Espírito Santo",
  .(
    REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10),
    QTD_PESSOAS = sum(QTD_DEN_9_10),
    QTD_AMOSTRAS = sum(QTD_AMOSTRAS)
  ),
  by = c("CAT_POSICAO_OCUPACAO_AGREG")
][order(-REND_HAB_REAL)]

media_rend <- 
  round(
    sum(
      dado$QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(dado$QTD_DEN_9_10),
      decimais)


tab_v08[, monetario := paste("R$", format(round(REND_HAB_REAL, decimais),
                                          big.mark = ".",
                                          decimal.mark = ",",
                                          nsmall = decimais))]

# construindo o grafico ---------------------------------------------------

s2_g8 <-
  ggplot(tab_v08) +
  geom_col(aes(REND_HAB_REAL, reorder(CAT_POSICAO_OCUPACAO_AGREG, REND_HAB_REAL)),
    fill = cores$AZUL_ESCURO, width = 0.6
  ) +
  geom_vline(
    xintercept = media_rend,
    color = "red",
    linetype = "dashed",
    size = 1
  ) + 
  annotate(
    "text",
    x = media_rend,
    y = 1.5,
    label = paste0(
      "Média: R$ ",
      formatC(
        media_rend, 
        format = "f", 
        big.mark = ".", 
        decimal.mark = ",", 
        digits = decimais)),
    color = "red",
    hjust = -0.1,
    size = 4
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
  scale_y_discrete(expand = expansion(add = c(0, 0.5))) +
  theme(
    panel.background = element_rect(fill = "white"),
    panel.grid.major.x = element_line(color = "#A8BAC4", size = 0.3),
    axis.ticks.length = unit(0, "mm"),
    axis.title = element_blank(),
    axis.line.y.left = element_blank(),
    axis.text.y = element_blank(),
    axis.text.x = 
      element_text(
        family = fonte_corpo, 
        size = 16
      )
  ) +
  geom_shadowtext(
    # data = subset(tab_v08, REND_HAB_REAL < 3000),
    aes(REND_HAB_REAL, y = CAT_POSICAO_OCUPACAO_AGREG, label = monetario),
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
    aes(0, y = CAT_POSICAO_OCUPACAO_AGREG,
        label = CAT_POSICAO_OCUPACAO_AGREG),
    hjust = 0,
    nudge_x = 0.3,
    colour = "white",
    family = fonte_corpo,
    size = 5
  ) +
  labs(
    title = "Rendimento habitual real médio - R$",
    subtitle = "Espírito Santo - Posição na ocupação - 2025"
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

s2_g8
# saída -------------------------------------------------------------------

ggsave(file = "2025/graficos_2025/saidas/g2-rendimento/s2_g8.svg", 
       plot = s2_g8, 
       width = largura_grafico,
       height = altura_grafico)
