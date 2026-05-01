


# série histórica ---------------------------------------------------------




# treemap -----------------------------------------------------------------




# nível de instrução ------------------------------------------------------




# posição na ocupação -----------------------------------------------------



# faixa etária ------------------------------------------------------------

dt_es_fx_etaria

s1_g5 <- 
  ggplot(dt_es_fx_etaria, aes(x = CAT_FX_ETARIA, y = percent)) +
  geom_bar(stat = "identity", fill = cores$AZUL_ESCURO) +  
  theme_minimal( base_size = 14
  ) +  
  theme(
    plot.title = element_text(
      family = fonte_titulo, 
      size = 22
    ),
    plot.subtitle = element_text(
      family = fonte_corpo,
      color = cores$CINZA_ESCURO,
      size = 18
    ),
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
          format(round(percent, decimais), big.mark = ".", decimal.mark = ","),
          "%"
        )
    ), 
    vjust = -0.5, 
    hjust = 0.5,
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
  ggtitle("Percentual de pessoas ocupadas no setor criativo por faixa etária",
          subtitle = "Espírito Santo - 2025") + 
  xlab("") +  
  ylab("") 

s1_g5

# saída -------------------------------------------------------------------

ggsave(file = "2025/nova_analise_2025/z-graficos/s1_g5.svg", 
       plot = s1_g5, 
       width = plot_width,
       height = plot_height)

