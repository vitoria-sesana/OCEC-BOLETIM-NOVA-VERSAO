# Gráficos Rendimento
# Responsável: Victor Nunes Toscano

# tabela do gráfico -------------------------------------------------------
tab_v04 <- dado[
  CAT_ANO == 2025 &
    CAT_ATIV_CRIATIVA == "Criativo",
  .(
    REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10),
    QTD_PESSOAS = sum(QTD_DEN_9_10),
    QTD_AMOSTRAS = sum(QTD_AMOSTRAS)
  ),
  by = c("CAT_SEXO", "CAT_LOCAL")
][order(CAT_LOCAL, CAT_SEXO)]

tab_v04 <- dcast(tab_v04, CAT_LOCAL ~ CAT_SEXO, value.var = "REND_HAB_REAL")


tab_v04[, dif := Masculino - Feminino]
tab_v04[, ponto_medio := (Masculino + Feminino)/2]

# construindo o grafico ---------------------------------------------------

# saída -------------------------------------------------------------------
s2_g4 <-
  ggplot(tab_v04) +
  geom_segment(aes(x = factor(CAT_LOCAL, 
                              levels = c("Espírito Santo", "Sudeste",  "Brasil")),
                   xend = CAT_LOCAL, 
                   y = Feminino,
                   yend = Masculino),
               color = "grey70", size = 1
  ) + 
  geom_point(aes(x = CAT_LOCAL, 
                 y = Feminino,
                 color = "Feminino"),
             size = 4
  ) + 
  geom_point(aes(x = CAT_LOCAL,
                 y = Masculino,
                 color = "Masculino"),
             size = 4
  ) +
  geom_text(aes(x = CAT_LOCAL, 
                y = Feminino, 
                label = paste0("R$ ", format(round(Feminino, decimais), big.mark = ".", decimal.mark = ","))), 
            vjust = -1.3, 
            color = cores$AZUL_CLARO,
            size = 4
  ) + 
  geom_text(aes(x = CAT_LOCAL, 
                y = Masculino, 
                label =paste0("R$ ", format(round(Masculino, decimais), big.mark = ".", decimal.mark = ","))), 
            vjust = -1.3, 
            color = cores$AZUL_ESCURO, 
            size = 4
  ) + 
  geom_text(aes(
    x = CAT_LOCAL, 
    y = ponto_medio,  # Calcula o ponto médio
    label = paste0(
      "R$ ",
      format(
        round(dif, decimais),
        big.mark = ".",
        decimal.mark = ","))
  ), 
  vjust = -1.3, 
  color = cores$VERMELHO, 
  size = 4
  ) +
  scale_y_continuous(
    limits = c(2000, 5500),
    breaks = seq(2000, 5200, by = 500),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "R$ "
    ),
    expand = c(0,0)
  ) +
  coord_flip() + 
  scale_color_manual(
    values = c(
      "Feminino" = cores$AZUL_CLARO,
      "Masculino" = cores$AZUL_ESCURO
    ), 
    name = "Gênero" 
  ) +
  labs(
    title = "Diferença de rendimentos habituais reais entre gêneros",
    subtitle = "Segmentos criativos, regiões selecionadas - 2025",
    x = "",
    y = ""
  ) +
  theme(
    panel.grid = element_blank(),
    panel.background = element_blank(),
    axis.text.x = element_text(family = fonte_corpo, size = tam_fonte*1.2), 
    axis.text.y = element_text(family = fonte_corpo, size = tam_fonte*1.2), 
    plot.title = element_text(family = fonte_titulo, face = "bold", size = tam_fonte*1.6, hjust = 0), # Alinhar título à esquerda
    plot.subtitle = element_text(family = fonte_corpo, size = tam_fonte*1.2, face = "italic", hjust = 0), # Alinhar subtítulo à esquerda
    legend.position = "bottom", 
    plot.title.position = "plot" 
  )

s2_g4
# saída -------------------------------------------------------------------

ggsave(
  file = "2025/graficos_2025/saidas/g2-rendimento/s2_g4.svg",
  plot = s2_g4,
  width = largura_grafico,
  height = altura_grafico
)
