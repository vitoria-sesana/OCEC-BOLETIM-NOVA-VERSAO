# Gráficos Rendimento
# Responsável: Vitória Nascimento de Jesus Sesana 
# Nível de instrução

# filtrando e agrupando ---------------------------------------------------

r6 <- 
  dado[CAT_ANO == 2025 & 
         CAT_LOCAL == "Espírito Santo" &
         CAT_ATIV_CRIATIVA == "Criativo", 
           .(soma_amostras = sum(QTD_AMOSTRAS),
             soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)), 
           by = CAT_INSTRUCAO]


# criando variáveis para o gráfico ----------------------------------------

r6[, 
   percent := 
     round(soma_ocupados / sum(soma_ocupados) * 100, decimais)]
r6[, 
   CAT_INSTRUCAO_2 := 
     stringr::str_replace(CAT_INSTRUCAO, " ", "\n")]


ordem_desejada <- c("Sem\ninstrução", 
                    "Fundamental\nIncompleto",
                    "Fundamental\nCompleto",
                    "Médio\nIncompleto",
                    "Médio\nCompleto",  
                    "Superior\nIncompleto",  
                    "Superior\nCompleto")

# gráfico -----------------------------------------------------------------

s1_g6 <- 
  ggplot(
    r6, 
    aes(x = factor(CAT_INSTRUCAO_2,
                   levels = ordem_desejada),
        y = percent)
    ) +
  geom_bar(
    stat = "identity",
    fill = cores$AZUL_ESCURO
    ) +  
  theme(
    axis.text = element_text(size = 12),
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(), 
    panel.background = element_blank(),
    panel.grid.major.x = element_blank(), 
    panel.grid.major.y = element_blank()
  ) +  
  geom_text(
    aes(
      label = 
        paste0(
          format(
            percent, 
            nsmall = decimais,
            decimal.mark = "," ), 
          "%")),
      hjust = -0.1,
      # nudge_x = 0.3,
      colour = cores$AZUL_ESCURO,
      family = fonte_corpo,
      size = 8
    ) +
  scale_y_continuous(
    limits = c(0, 50), 
    breaks = seq(0, 50, by = 5),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      suffix = "%"
    ),
    ) +
  ggtitle("Percentual de pessoas ocupadas por grau de instrução",
          subtitle = " Espírito Santo - 2025") +  
  xlab("Nível de instrução") +  
  ylab("Percentual (%)") +  
  theme(
    plot.title = element_text(face = "bold"),  
    plot.subtitle = element_text(color = cores$CINZA_ESCURO) 
  ) + coord_flip()

s1_g6

# saída -------------------------------------------------------------------

ggsave(file = "2025/graficos_2025/saidas/g1-ocupacao/s1_g6.svg", 
       plot = s1_g6, 
       width = largura_grafico,
       height = altura_grafico)

