# perfil dos trabalhadores da gastronomia

# trabalhadores do setor criativo, do segmento gastronomia no ES em 2025

# recorte boletim 2025 ----------------------------------------------------

dt_mulheres <- dado[
  CAT_LOCAL == "Espírito Santo" & 
    CAT_ATIV_CRIATIVA == "Criativo" &
    CAT_ANO == 2025 & 
    CAT_SEXO == "Feminino" 
]

# ocupados ----------------------------------------------------------------

dt_mulheres_ocupadas <- 
  dt_mulheres[,
              .(
                soma_amostras = sum(QTD_AMOSTRAS),
                soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
                ),
              by = CAT_SEXO
]

dt_mulheres_ocupadas[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais)]
dt_mulheres_ocupadas[, percent_acum := cumsum(percent)]
dt_mulheres_ocupadas


# segmento criativo -------------------------------------------------------

dt_mulheres_ocupacao_segmento <- 
  dt_mulheres[, .(
    soma_amostras = sum(QTD_AMOSTRAS),
    soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
  ),
  by = seg_ativ
  ]

dt_mulheres_ocupacao_segmento[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais)]
dt_mulheres_ocupacao_segmento[, percent_acum := cumsum(percent)]
dt_mulheres_ocupacao_segmento

# renda -------------------------------------------------------------------

dt_mulheres_renda <- 
  dt_mulheres[, .(
    REND_HAB_REAL = sum(QTD_MASSA_REND_HAB_TODOS_REAL_NUM_10) / sum(QTD_DEN_9_10),
    QTD_PESSOAS = sum(QTD_OCUPADOS_NUM_1_3),
    QTD_AMOSTRAS = sum(QTD_AMOSTRAS))][order(-REND_HAB_REAL)]


dt_mulheres_renda[, monetario := paste("R$",
                                          format(round(REND_HAB_REAL, decimais),
                                                 big.mark = ".", 
                                                 decimal.mark = ",",
                                                 nsmall = decimais))]


dt_mulheres_renda

# informalidade -----------------------------------------------------------

dt_mulheres_formalidade <- 
  dt_mulheres[, .(
    soma_amostras = sum(QTD_AMOSTRAS),
    soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
  ),
  by = CAT_TRAB_FORMAL
  ]

dt_mulheres_formalidade[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais)]
dt_mulheres_formalidade[, percent_acum := cumsum(percent)]
dt_mulheres_formalidade

# raça --------------------------------------------------------------------

dt_mulheres_raca <- 
  dt_mulheres[, .(
    soma_amostras = sum(QTD_AMOSTRAS),
    soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
  ),
  by = CAT_COR_RACA_2 # CAT_COR_RACA
  ]

dt_mulheres_raca[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais)]
dt_mulheres_raca[, percent_acum := cumsum(percent)]
dt_mulheres_raca


# posição na ocupação -----------------------------------------------------

dt_mulheres_posicao <- 
  dt_mulheres[, .(
    soma_amostras = sum(QTD_AMOSTRAS),
    soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
  ),
  by = CAT_POSICAO_OCUPACAO_2 # CAT_POSICAO_OCUPACAO
  ]

dt_mulheres_posicao[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais)]
dt_mulheres_posicao[, percent_acum := cumsum(percent)]
dt_mulheres_posicao


# nível de instrução ------------------------------------------------------

dt_mulheres_instrucao <- 
  dt_mulheres[, .(
    soma_amostras = sum(QTD_AMOSTRAS),
    soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
  ),
  by = CAT_INSTRUCAO_2
  ]

dt_mulheres_instrucao <- dt_mulheres_instrucao[order(CAT_INSTRUCAO_2)]
dt_mulheres_instrucao[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais)]
dt_mulheres_instrucao[, percent_acum := cumsum(percent)]


# faixa etária ------------------------------------------------------------

dt_mulheres_fx_etaria <- 
  dt_mulheres[, .(
    soma_amostras = sum(QTD_AMOSTRAS),
    soma_ocupados = sum(QTD_OCUPADOS_NUM_1_3)
  ),
  by = CAT_FX_ETARIA # CAT_FX_ETARIA_2
  ]

dt_mulheres_fx_etaria <- dt_mulheres_fx_etaria[order(CAT_FX_ETARIA)]
dt_mulheres_fx_etaria[, percent := round(soma_ocupados / sum(soma_ocupados) * 100, decimais)]
dt_mulheres_fx_etaria[, percent_acum := cumsum(percent)]




# saída gráfico -----------------------------------------------------------

gg_mulher_instrucao <- 
  ggplot(
    dt_mulheres_instrucao, 
    aes(x = CAT_INSTRUCAO_2,
        y = percent)
  ) +
  geom_bar(
    stat = "identity",
    fill = cores$AZUL_ESCURO
  ) +  
  theme_minimal(base_size = 16) +
  theme(
    # axis.text = element_text(size = 12),
    panel.background = element_blank(),
    panel.grid.major.x = element_line(size = 0.7),
    panel.grid.minor.x = element_blank(), # element_line(size = 0.7),
    panel.grid.major.y = element_blank(),
    plot.title = element_text(face = "bold"),  
    plot.subtitle = element_text(color = cores$CINZA_ESCURO)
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
    # size = 5
  ) +
  scale_y_continuous(
    limits = c(0, 60), 
    breaks = seq(0, 60, by = 5),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      suffix = "%"
    ),
  ) +
  ggtitle("Mulheres de pessoas ocupadas por grau de instrução",
          subtitle = " Espírito Santo - 2025") +  
  xlab("Nível de instrução") +  
  ylab("Percentual (%)") +  
  coord_flip()

gg_mulher_instrucao

# saída -------------------------------------------------------------------

ggsave(file = "2025/nova_analise_2025/z-graficos/gg_mulher_instrucao.svg", 
       plot = gg_mulher_instrucao, 
       width = plot_width,
       height = plot_height)


# análises ----------------------------------------------------------------

dt_mulheres_ocupadas
dt_mulheres_ocupacao_segmento
dt_mulheres_renda
dt_mulheres_formalidade

dt_mulheres_raca
dt_mulheres_posicao
dt_mulheres_instrucao

dt_mulheres_fx_etaria

