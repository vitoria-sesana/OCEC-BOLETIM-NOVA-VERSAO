# Gráficos Informalidade
# Responsável: Victor Nunes Toscano

# tabela do gráfico -------------------------------------------------------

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

tab_z5 <- 
  dado[
    CAT_ANO == 2025 &
      CAT_LOCAL == "Espírito Santo" & 
      CAT_FX_ETARIA_AGRUP %in% c("Jovens", "Adultos", "Idosos") &
      CAT_CONDICAO_OCUPACAO == "Ocupados",
    .(
      amostras_informal =
        sum(QTD_PESSOAS[CAT_TRAB_FORMAL == "Informal"]),

      amostras_informal_criativo =
        sum(QTD_PESSOAS[
          CAT_TRAB_FORMAL == "Informal" &
            CAT_ATIV_CRIATIVA == "Criativo"])
          ),
    by = c("CAT_FX_ETARIA_AGRUP")
  ]

tab_z5[, tx_informal := (amostras_informal/sum(amostras_informal))*100]


tab_z5[,
       tx_informal_criativos := 
         (amostras_informal_criativo/sum(amostras_informal_criativo))*100]


tab_z5[, 
       CAT_FX_ETARIA_AGRUP :=
         factor(CAT_FX_ETARIA_AGRUP, levels = c("Jovens",
                                                "Adultos",
                                                "Idosos"))]
s3_g5 <- 
  ggplot(tab_z5, aes(x = CAT_FX_ETARIA_AGRUP, y = tx_informal_criativos)) +
  geom_bar(stat = "identity", fill = cores$AZUL_ESCURO) +  
  geom_line(
    aes(y = tx_informal, group = 1),
    color = cores$CINZA_ESCURO, size = 1) +
  geom_point(aes(y = tx_informal ),
             color = cores$CINZA_ESCURO,
             size = 2) +
  geom_text(
    aes(
      y = tx_informal ,
      label = paste0(
        format(
          round(tx_informal , decimais), 
          big.mark = ".",
          decimal.mark = ","),
        "%")
    ),
    vjust = ifelse(20 < tab_z5$tx_informal  & tab_z5$tx_informal  < 40, 2,-2),
    hjust = -0.1,
    color = cores$CINZA_ESCURO,
    size = 4
  ) +
  theme_minimal() +  
  theme(
    axis.text = element_text(size = 12),
    axis.ticks = element_blank(),
    axis.text.x = element_text(angle = 0),
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(), 
    panel.background = element_blank(),
    panel.grid.major.x = element_blank(), 
    panel.grid.major.y = element_line(color = "gray", size = 0.5) 
  ) +  
  geom_text(
    aes(
      label = 
        paste0(
          format(round(tx_informal_criativos, decimais), big.mark = ".", decimal.mark = ","),
          "%"
        )
    ), 
    vjust = -0.5, 
    hjust = 2,
    colour = cores$AZUL_ESCURO,
    size = 5) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 10),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      suffix = "%"
    )
  ) +
  ggtitle("Taxa de informalidade do setor criativo - %",
          subtitle = "Espírito Santo - Faixa etária - 2025") + 
  xlab("") +  
  ylab("") +  
  theme(
    plot.title = element_text(
      family = fonte_titulo, 
      size = 22
    ),
    plot.subtitle = element_text(
      family = fonte_corpo,
      color = cores$CINZA_ESCURO,
      size = 18
    )
  )

s3_g5

# saida -------------------------------------------------------------------

ggsave(
  file = "2025/graficos_2025/saidas/g3-formalidade/s3_g5.svg",
  plot = s3_g5,
  width = largura_grafico,
  height = altura_grafico
)


