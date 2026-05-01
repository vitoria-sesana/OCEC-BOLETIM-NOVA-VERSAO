# geral
dt_rend_geral <- 
  dado[
    CAT_CONDICAO_OCUPACAO == "Ocupados" &
      CAT_ATIV_CRIATIVA == "Criativo" &
      CAT_ANO == 2025  
    ,
    .(REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10)), # QTD_OCUPADOS_NUM_1_3
    by = c("CAT_ANO", "CAT_LOCAL", "CAT_ATIV_CRIATIVA")
  ][ order(CAT_LOCAL, CAT_ATIV_CRIATIVA, CAT_ANO) ]

dt_rend_geral

# segmentos
dt_rend_seg <- 
  dado[
    CAT_CONDICAO_OCUPACAO == "Ocupados" &
      CAT_ATIV_CRIATIVA == "Criativo" &
      CAT_ANO == 2025  
    ,
    .(REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10)), # QTD_OCUPADOS_NUM_1_3
    by = c("CAT_ANO", "CAT_LOCAL", "CAT_ATIV_CRIATIVA", "seg_ativ")
  ][ order(CAT_LOCAL, CAT_ATIV_CRIATIVA, CAT_ANO, seg_ativ) ]

# mulheres
dt_rend_mulheres <- 
  dado[
    CAT_CONDICAO_OCUPACAO == "Ocupados" &
      CAT_ATIV_CRIATIVA == "Criativo" &
      CAT_ANO == 2025 &
      CAT_SEXO == "Feminino" 
    ,
    .(REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10)), # QTD_OCUPADOS_NUM_1_3
    by = c("CAT_ANO", "CAT_LOCAL", "CAT_ATIV_CRIATIVA")
  ][ order(CAT_LOCAL, CAT_ATIV_CRIATIVA, CAT_ANO) ]

# negros
dt_rend_negros <- 
  dado[
    CAT_CONDICAO_OCUPACAO == "Ocupados" &
      CAT_ATIV_CRIATIVA == "Criativo" &
      CAT_ANO == 2025 &
      CAT_COR_RACA  %in% c("Preta", "Parda ") 
    ,
    .(REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10)), # QTD_OCUPADOS_NUM_1_3
    by = c("CAT_ANO", "CAT_LOCAL", "CAT_ATIV_CRIATIVA")
  ][ order(CAT_LOCAL, CAT_ATIV_CRIATIVA, CAT_ANO) ]



# geral -------------------------------------------------------------------

gg_rend_geral <- 
  dt_rend_geral %>% 
  mutate(
    CAT_LOCAL = factor(CAT_LOCAL, levels = c( "Espírito Santo", "Sudeste", "Brasil"))
  ) %>% 
  ggplot(
    aes(x = CAT_LOCAL,
        y = REND_HAB_REAL)
  ) +
  geom_bar(
    stat = "identity",
    fill = cores$AZUL_ESCURO
  ) +  
  theme_minimal(base_size = 16) +
  theme(
    # axis.text = element_text(size = 12)
    panel.background = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(), # element_line(size = 0.7),
    panel.grid.minor.y = element_blank(),
    plot.title = element_text(face = "bold"),  
    plot.subtitle = element_text(color = cores$CINZA_ESCURO)
  ) +  
  geom_text(
    aes(
      label = 
        paste0(
          "R$",
          format(round(REND_HAB_REAL, decimais),
                 big.mark = ".", 
                 decimal.mark = ",",
                 nsmall = decimais))
      ),
    hjust = 0.5,
    vjust = -1.5,
    # nudge_x = 0.3,
    colour = cores$AZUL_ESCURO,
    family = fonte_corpo,
    # size = 5
  ) +
  scale_y_continuous(
    limits = c(0,7000),
    breaks = seq(0, 7000, by = 500),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "R$"
    ),
  ) +
  ggtitle("Rendimento habitual médio geral por região") +
  xlab("Região") +  
  ylab("Rendimento") 


# gastronomia -------------------------------------------------------------

gg_rend_gastronomia <- 
  dt_rend_seg %>% 
  filter(
    seg_ativ == "Gastronomia"
  ) %>% 
  mutate(
    CAT_LOCAL = factor(CAT_LOCAL, levels = c( "Espírito Santo", "Sudeste", "Brasil"))
  ) %>% 
  ggplot(
    aes(x = CAT_LOCAL,
        y = REND_HAB_REAL)
  ) +
  geom_bar(
    stat = "identity",
    fill = cores$AZUL_ESCURO
  ) +  
  theme_minimal(base_size = 16) +
  theme(
    # axis.text = element_text(size = 12)
    panel.background = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(), # element_line(size = 0.7),
    panel.grid.minor.y = element_blank(),
    plot.title = element_text(face = "bold"),  
    plot.subtitle = element_text(color = cores$CINZA_ESCURO)
  ) +  
  geom_text(
    aes(
      label = 
        paste0(
          "R$",
          format(round(REND_HAB_REAL, decimais),
                 big.mark = ".", 
                 decimal.mark = ",",
                 nsmall = decimais))
    ),
    hjust = 0.5,
    vjust = -1.5,
    # nudge_x = 0.3,
    colour = cores$AZUL_ESCURO,
    family = fonte_corpo,
    # size = 5
  ) +
  scale_y_continuous(
    limits = c(0,7000),
    breaks = seq(0, 7000, by = 500),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "R$"
    ),
  ) +
  ggtitle("Rendimento habitual médio por região na gastronomia") +
  xlab("Região") +  
  ylab("Rendimento") 


# tecnologia --------------------------------------------------------------

gg_rend_tecnologia <- 
  dt_rend_seg %>% 
  filter(
    seg_ativ == "Tecnologia"
  ) %>% 
  mutate(
    CAT_LOCAL = factor(CAT_LOCAL, levels = c( "Espírito Santo", "Sudeste", "Brasil"))
  ) %>% 
  ggplot(
    aes(x = CAT_LOCAL,
        y = REND_HAB_REAL)
  ) +
  geom_bar(
    stat = "identity",
    fill = cores$AZUL_ESCURO
  ) +  
  theme_minimal(base_size = 16) +
  theme(
    # axis.text = element_text(size = 12)
    panel.background = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(), # element_line(size = 0.7),
    panel.grid.minor.y = element_blank(),
    plot.title = element_text(face = "bold"),  
    plot.subtitle = element_text(color = cores$CINZA_ESCURO)
  ) +  
  geom_text(
    aes(
      label = 
        paste0(
          "R$",
          format(round(REND_HAB_REAL, decimais),
                 big.mark = ".", 
                 decimal.mark = ",",
                 nsmall = decimais))
    ),
    hjust = 0.5,
    vjust = -1.5,
    # nudge_x = 0.3,
    colour = cores$AZUL_ESCURO,
    family = fonte_corpo,
    # size = 5
  ) +
  scale_y_continuous(
    limits = c(0,7000),
    breaks = seq(0, 7000, by = 500),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "R$"
    ),
  ) +
  ggtitle("Rendimento habitual médio por região na tecnologia") +
  xlab("Região") +  
  ylab("Rendimento") 

# cultura -----------------------------------------------------------------

gg_rend_cultura <- 
  dt_rend_seg %>% 
  filter(
    seg_ativ == "Cultura"
  ) %>% 
  mutate(
    CAT_LOCAL = factor(CAT_LOCAL, levels = c( "Espírito Santo", "Sudeste", "Brasil"))
  ) %>% 
  ggplot(
    aes(x = CAT_LOCAL,
        y = REND_HAB_REAL)
  ) +
  geom_bar(
    stat = "identity",
    fill = cores$AZUL_ESCURO
  ) +  
  theme_minimal(base_size = 16) +
  theme(
    # axis.text = element_text(size = 12)
    panel.background = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(), # element_line(size = 0.7),
    panel.grid.minor.y = element_blank(),
    plot.title = element_text(face = "bold"),  
    plot.subtitle = element_text(color = cores$CINZA_ESCURO)
  ) +  
  geom_text(
    aes(
      label = 
        paste0(
          "R$",
          format(round(REND_HAB_REAL, decimais),
                 big.mark = ".", 
                 decimal.mark = ",",
                 nsmall = decimais))
    ),
    hjust = 0.5,
    vjust = -1.5,
    # nudge_x = 0.3,
    colour = cores$AZUL_ESCURO,
    family = fonte_corpo,
    # size = 5
  ) +
  scale_y_continuous(
    limits = c(0,7000),
    breaks = seq(0, 7000, by = 500),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "R$"
    ),
  ) +
  ggtitle("Rendimento habitual médio por região na cultura") +
  xlab("Região") +  
  ylab("Rendimento") 

# mulheres ----------------------------------------------------------------

gg_rend_mulheres <- 
  dt_rend_mulheres %>% 
  mutate(
    CAT_LOCAL = factor(CAT_LOCAL, levels = c( "Espírito Santo", "Sudeste", "Brasil"))
  ) %>% 
  ggplot(
    aes(x = CAT_LOCAL,
        y = REND_HAB_REAL)
  ) +
  geom_bar(
    stat = "identity",
    fill = cores$AZUL_ESCURO
  ) +  
  theme_minimal(base_size = 16) +
  theme(
    # axis.text = element_text(size = 12)
    panel.background = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(), # element_line(size = 0.7),
    panel.grid.minor.y = element_blank(),
    plot.title = element_text(face = "bold"),  
    plot.subtitle = element_text(color = cores$CINZA_ESCURO)
  ) +  
  geom_text(
    aes(
      label = 
        paste0(
          "R$",
          format(round(REND_HAB_REAL, decimais),
                 big.mark = ".", 
                 decimal.mark = ",",
                 nsmall = decimais))
    ),
    hjust = 0.5,
    vjust = -1.5,
    # nudge_x = 0.3,
    colour = cores$AZUL_ESCURO,
    family = fonte_corpo,
    # size = 5
  ) +
  scale_y_continuous(
    limits = c(0,7000),
    breaks = seq(0, 7000, by = 500),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "R$"
    ),
  ) +
  ggtitle("Rendimento habitual médio por região das mulheres") +
  xlab("Região") +  
  ylab("Rendimento") 

# raça --------------------------------------------------------------------

gg_rend_negros <- 
  dt_rend_negros %>% 
  mutate(
    CAT_LOCAL = factor(CAT_LOCAL, levels = c( "Espírito Santo", "Sudeste", "Brasil"))
  ) %>% 
  ggplot(
    aes(x = CAT_LOCAL,
        y = REND_HAB_REAL)
  ) +
  geom_bar(
    stat = "identity",
    fill = cores$AZUL_ESCURO
  ) +  
  theme_minimal(base_size = 16) +
  theme(
    # axis.text = element_text(size = 12)
    panel.background = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(), # element_line(size = 0.7),
    panel.grid.minor.y = element_blank(),
    plot.title = element_text(face = "bold"),  
    plot.subtitle = element_text(color = cores$CINZA_ESCURO)
  ) +  
  geom_text(
    aes(
      label = 
        paste0(
          "R$",
          format(round(REND_HAB_REAL, decimais),
                 big.mark = ".", 
                 decimal.mark = ",",
                 nsmall = decimais))
    ),
    hjust = 0.5,
    vjust = -1.5,
    # nudge_x = 0.3,
    colour = cores$AZUL_ESCURO,
    family = fonte_corpo,
    # size = 5
  ) +
  scale_y_continuous(
    limits = c(0,7000),
    breaks = seq(0, 7000, by = 500),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "R$"
    ),
  ) +
  ggtitle("Rendimento habitual médio por região dos trabalhadores \n negros") +
  xlab("Região") +  
  ylab("Rendimento") 


# visualização ------------------------------------------------------------

gg_rend_geral
gg_rend_gastronomia
gg_rend_tecnologia
gg_rend_cultura
gg_rend_mulheres
gg_rend_negros

# saídas ------------------------------------------------------------------

ggsave(
  file = "2025/nova_analise_2025/z-graficos/gg_rend_geral.svg", 
  plot = gg_rend_geral, 
  width = plot_width,
  height = plot_height
  )

ggsave(
  file = "2025/nova_analise_2025/z-graficos/gg_rend_gastronomia.svg", 
  plot = gg_rend_gastronomia, 
  width = plot_width,
  height = plot_height
)

ggsave(
  file = "2025/nova_analise_2025/z-graficos/gg_rend_cultura.svg", 
  plot = gg_rend_cultura, 
  width = plot_width,
  height = plot_height
)


ggsave(
  file = "2025/nova_analise_2025/z-graficos/gg_rend_tecnologia.svg", 
  plot = gg_rend_tecnologia, 
  width = plot_width,
  height = plot_height
)

ggsave(
  file = "2025/nova_analise_2025/z-graficos/gg_rend_mulheres.svg", 
  plot = gg_rend_mulheres, 
  width = plot_width,
  height = plot_height
)


ggsave(
  file = "2025/nova_analise_2025/z-graficos/gg_rend_negros.svg", 
  plot = gg_rend_negros, 
  width = plot_width,
  height = plot_height
)
