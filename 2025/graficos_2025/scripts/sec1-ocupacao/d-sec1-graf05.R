# Gráficos Rendimento
# Responsável: Vitória Nascimento de Jesus Sesana 
# Faixa etária 

# modificando as categorias -----------------------------------------------
# dado[, CAT_FX_ETARIA_2 := data.table::fcase(
#   CAT_FX_ETARIA %in% c("14 Anos",
#                        "15 a 17 Anos",
#                        "18 a 24 Anos",
#                        "25 a 29 Anos"), 
#   "Jovens",
#   CAT_FX_ETARIA %in% c("30 a 39 Anos", 
#                        "40 a 49 Anos", 
#                        "50 a 64 Anos"), 
#   "Adultos",
#   CAT_FX_ETARIA %in% c("65 Anos ou mais"), 
#   "Idosos",
#   default = ""
# )]
# 
# # filtrando e agrupando ---------------------------------------------------
# 
# r5 <- dado[CAT_ANO == 2025 & 
#              CAT_LOCAL == "Espírito Santo" &
#            CAT_CONDICAO_OCUPACAO == "Ocupados",
#           .(soma_amostras = sum(QTD_AMOSTRAS),
#             soma_criativos = sum(QTD_OCUPADOS_NUM_1_3[CAT_ATIV_CRIATIVA == "Criativo"]),
#             soma_ocupados_total = sum(QTD_OCUPADOS_NUM_1_3)), 
#           by = CAT_FX_ETARIA_2]
# 
# # criando variáveis para o gráfico  ---------------------------------------
# 
# r5[,
#    pct_ocupados_criativos :=
#      round(soma_criativos / sum(soma_criativos) * 100, decimais)]
# 
# r5[,
#    pct_ocupados_total :=
#      round(soma_ocupados_total / sum(soma_ocupados_total) * 100, decimais)]
# 
# r5[, 
#    CAT_FX_ETARIA_2 :=
#      stringr::str_replace_all(CAT_FX_ETARIA_2, " Anos", "\n Anos \n")]
# 
# r5[, 
#    CAT_FX_ETARIA_2 :=
#      factor(CAT_FX_ETARIA_2, levels = c("Jovens",
#                                         "Adultos",
#                                         "Idosos"))]
# r5 <- r5 %>% 
#   select(
#   CAT_FX_ETARIA_2, pct_ocupados_total, pct_ocupados_criativos 
# )
# 
# r5 <- tidyr::pivot_longer(
#   data = r5,  
#   cols = c("pct_ocupados_criativos", "pct_ocupados_total"),
#   names_to = "ocupacao",
#   values_to = "percent"
#   ) %>% 
#   mutate(
#     ocupacao = stringr::str_replace(
#       ocupacao,
#       "pct_ocupados_criativos",
#       "Pessoas ocupadas em atividades criativas"),
#     ocupacao = stringr::str_replace(
#       ocupacao,
#       "pct_ocupados_total",
#       "Pessoas ocupadas"), 
#     ocupacao = factor(
#       ocupacao,
#       levels = c(
#         "Pessoas ocupadas em atividades criativas",
#         "Pessoas ocupadas"
#       )
#   ))
# 
# 
# # gráfico -----------------------------------------------------------------
# 
# s1_g5 <- 
#   ggplot(r5, aes(x = CAT_FX_ETARIA_2, y = percent, fill = ocupacao)) +
#   geom_bar(
#     stat = "identity", 
#     position = "dodge"
#     ) +
#   theme_minimal() +  
#   theme(
#     axis.text = element_text(size = 12),
#     axis.ticks = element_blank(),
#     axis.text.x = element_text(angle = 0),
#     legend.position = "bottom",
#     panel.grid.major = element_blank(),  
#     panel.grid.minor = element_blank(), 
#     panel.background = element_blank(),
#     panel.grid.major.x = element_blank(), 
#     panel.grid.major.y = element_line(color = "gray", size = 0.5) 
#   ) +  
#   geom_text(
#     aes(
#       label = 
#         paste0(
#           format(
#             percent, 
#             nsmall = decimais,
#             decimal.mark = ","), 
#           "%")
#     ), 
#     colour = cores$AZUL_ESCURO,
#     size = 5,
#     position = position_dodge(width = 0.9),  # Ajusta a posição dos rótulos para acompanhar as barras
#     vjust = -0.5  # Eleva o rótulo para cima da barra
#   ) +
#   scale_y_continuous(
#     limits = c(0, 100), 
#     breaks = seq(0, 100, by = 10),
#     labels = scales::label_number(
#       big.mark = ".",
#       decimal.mark = ",",
#       suffix = "%"
#     ),
#     ) +
#   ggtitle(
#     "Percentual de ocupados e ocupados no setor criativo por faixa etária",
#     subtitle = "Espírito Santo - 2025") + 
#   xlab("") +  
#   ylab("") +  
#   theme(
#     plot.title = element_text(
#       family = fonte_titulo, 
#       size = 22
#     ),
#     plot.subtitle = element_text(
#       family = fonte_corpo,
#       color = cores$CINZA_ESCURO,
#       size = 18
#     )
#   ) +
#   scale_fill_manual(
#     values = c(
#       "Pessoas ocupadas em atividades criativas" = cores$AZUL_ESCURO,
#       "Pessoas ocupadas" = cores$CINZA_CLARO
#     ),
#     name = "Ocupação"
#   )
# 
# s1_g5

# grafico de linhas -------------------------------------------------------

dado[, CAT_FX_ETARIA_2 := data.table::fcase(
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

# filtrando e agrupando ---------------------------------------------------

r5 <- dado[CAT_ANO == 2025 & 
             CAT_LOCAL == "Espírito Santo" &
             CAT_CONDICAO_OCUPACAO == "Ocupados",
           .(soma_amostras = sum(QTD_AMOSTRAS),
             soma_criativos = sum(QTD_OCUPADOS_NUM_1_3[CAT_ATIV_CRIATIVA == "Criativo"]),
             soma_ocupados_total = sum(QTD_OCUPADOS_NUM_1_3)), 
           by = CAT_FX_ETARIA_2]

# criando variáveis para o gráfico  ---------------------------------------

r5[,
   percent :=
     round(soma_criativos / sum(soma_criativos) * 100, decimais)]

r5[,
   percent_total :=
     round(soma_ocupados_total / sum(soma_ocupados_total) * 100, decimais)]

r5[, 
   CAT_FX_ETARIA_2 :=
     stringr::str_replace_all(CAT_FX_ETARIA_2, " Anos", "\n Anos \n")]

r5[, 
   CAT_FX_ETARIA_2 :=
     factor(CAT_FX_ETARIA_2, levels = c("Jovens",
                                        "Adultos",
                                        "Idosos"))]


# gráfico -----------------------------------------------------------------

s1_g5 <- 
  ggplot(r5, aes(x = CAT_FX_ETARIA_2, y = percent)) +
  geom_bar(stat = "identity", fill = cores$AZUL_ESCURO) +  
  geom_line(
    aes(y = percent_total, group = 1),
    color = cores$CINZA_ESCURO, size = 1) +
  geom_point(aes(y = percent_total),
             color = cores$CINZA_ESCURO,
             size = 2) +
  geom_text(
    aes(
      y = percent_total,
      label = paste0(
        format(
          round(percent_total, decimais), 
          big.mark = ".",
          decimal.mark = ","),
        "%")
    ),
    vjust = ifelse(20 < r5$percent_total & r5$percent_total < 40, 2,-2),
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
          format(round(percent, decimais), big.mark = ".", decimal.mark = ","),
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
  ggtitle("Percentual de pessoas ocupadas no setor criativo por faixa etária",
          subtitle = "Espírito Santo - 2025") + 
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

s1_g5

# saída -------------------------------------------------------------------

ggsave(file = "2025/graficos_2025/saidas/g1-ocupacao/s1_g5.svg", 
       plot = s1_g5, 
       width = largura_grafico,
       height = altura_grafico)

