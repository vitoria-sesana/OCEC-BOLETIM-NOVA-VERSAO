# Gráficos informalidade
# Responsável: Victor Nunes Toscano

# tabela do gráfico -------------------------------------------------------

tab_z3 <- dado[
  CAT_ANO == 2025 &
    CAT_ATIV_CRIATIVA == "Criativo" &
    CAT_CONDICAO_OCUPACAO == "Ocupados" &
    CAT_TRAB_FORMAL == "Informal"
    ,
  .(
    QTD_PESSOAS = sum(QTD_PESSOAS)
  ),
  by = c("CAT_SEXO", "CAT_LOCAL")
][order(CAT_LOCAL, CAT_SEXO)]

col_gen <- tab_z3$CAT_SEXO
  
tab_z3 <-
  tab_z3[,
  .(TX_INFORMAL = (QTD_PESSOAS / sum(QTD_PESSOAS))*100)
  ,
  by = c("CAT_LOCAL")
       ]

tab_z3[,
       CAT_SEXO := col_gen
       ]
  

tab_z3 <- dcast(tab_z3, CAT_LOCAL ~ CAT_SEXO, value.var = "TX_INFORMAL")

tab_z3[, dif := abs(Masculino - Feminino)]
tab_z3[, ponto_medio := (Masculino + Feminino)/2]

tab_z3
# construindo o gráfico ---------------------------------------------------

s3_g3 <-
  ggplot(tab_z3) +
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
  geom_text(
    aes(
      x = CAT_LOCAL, 
      y = Feminino, 
      label =
        paste0(
          format(
            round(Feminino, decimais),
            big.mark = ".", 
            decimal.mark = ","),
          "%"
        )
      ), 
    vjust = -1.3, 
    color = cores$AZUL_CLARO,
    size = 4
  ) + 
  geom_text(
    aes(
      x = CAT_LOCAL, 
      y = Masculino, 
      label =
        paste0(
          format(
            round(Masculino, decimais),
            big.mark = ".", 
            decimal.mark = ","),
          "%"
          )
      ),
    vjust = -1.3, 
    color = cores$AZUL_ESCURO, 
    size = 4
  ) + 
  geom_text(aes(
    x = CAT_LOCAL, 
    y = ponto_medio,
    label = paste0(
      format(
        round(dif, decimais),
        big.mark = ".",
        decimal.mark = ","), 
      "%"
      )
  ), 
  vjust = -1.3, 
  color = cores$VERMELHO, 
  size = 4
  ) +
  scale_y_continuous(
    limits = c(45, 55),
    breaks = seq(45, 55, by = 5),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      suffix = "%"
    )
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
    title = "Diferença da taxa de informalidade entre gêneros",
    subtitle = "Segmentos criativos, regiões selecionadas - 2025",
    x = "",
    y = "%"
  ) +
  theme(
    panel.grid = element_blank(),
    panel.background = element_blank(),
    axis.text.x = element_text(family = fonte_corpo, size = tam_fonte*1.2), 
    axis.text.y = element_text(family = fonte_corpo, size = tam_fonte*1.2), 
    plot.title = element_text(family = fonte_titulo, face = "bold", size = tam_fonte*1.6, hjust = 0), # Alinhar título à esquerda
    plot.subtitle = element_text(family = fonte_corpo, size = tam_fonte*1.2, face = "italic", hjust = 0), # Alinhar subtítulo à esquerda
    legend.position = "bottom", 
    plot.title.position = "plot" # Posicionar o título no início do grid
  ) 

s3_g3
# graf --------------------------------------------------------------------

# ggplot(tab_z3) +
#   geom_segment(aes(x = CAT_LOCAL, xend = CAT_LOCAL, y = Feminino, yend = Masculino),
#                color = "grey70", size = 1
#   ) + # Linhas em cinza claro
#   geom_point(aes(x = CAT_LOCAL, y = Feminino, color = "Feminino", size = Feminino)) + # Pontos femininos com tamanho relativo ao valor
#   geom_point(aes(x = CAT_LOCAL, y = Masculino, color = "Masculino", size = Masculino)) + # Pontos masculinos com tamanho relativo ao valor
#   scale_y_continuous(
#     limits = c(30, 50),
#     breaks = seq(30, 50, by = 5)
#   ) +
#   coord_flip() + # Inverter os eixos
#   scale_color_manual(
#     values = c(
#       "Feminino" = cores$AZUL_CLARO,
#       "Masculino" = cores$AZUL_ESCURO
#     ), # Cores personalizadas
#     name = "Gênero" # Nome da legenda
#   ) +
#   scale_size_continuous(range = c(3, 6), name = "Valor") + # Escala para o tamanho dos pontos
#   labs(
#     title = "Diferença da taxa de informalidade entre gêneros",
#     subtitle = "Segmentos criativos, regiões selecionadas - 2025",
#     x = "",
#     y = "%"
#   ) +
#   theme(
#     panel.grid = element_blank(),
#     panel.background = element_blank(),
#     axis.text.x = element_text(family = fonte_corpo, size = tam_fonte*1.2), 
#     axis.text.y = element_text(family = fonte_corpo, size = tam_fonte*1.2), 
#     plot.title = element_text(family = fonte_titulo, face = "bold", size = tam_fonte*1.6, hjust = 0), # Alinhar título à esquerda
#     plot.subtitle = element_text(family = fonte_corpo, size = tam_fonte*1.2, face = "italic", hjust = 0), # Alinhar subtítulo à esquerda
#     legend.position = "bottom", 
#     plot.title.position = "plot" # Posicionar o título no início do grid
#   )

# saida -------------------------------------------------------------------

ggsave(
  file = "2025/graficos_2025/saidas/g3-formalidade/s3_g3.svg",
  plot = s3_g3,
  width = largura_grafico,
  height = altura_grafico
)

