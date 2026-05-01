# Gráficos Rendimento
# Responsável: Vitória Nascimento de Jesus Sesana
# Evolução do número de pessoas ocupadas no setor criativo por ano

# filtrando e agrupando ---------------------------------------------------

r1 <- dado[CAT_LOCAL == "Espírito Santo" & 
             QTD_OCUPADOS_NUM_1_3 > 0,
           .(
             Total =
               sum(
                 QTD_OCUPADOS_NUM_1_3
               ),
             Total_Criativos =
               round(
                 sum(
                   fifelse(
                     CAT_ATIV_CRIATIVA == "Criativo",
                     QTD_OCUPADOS_NUM_1_3,
                     0)),
                 0)
           ),
           by = c("CAT_ANO")
]

# gráfico -----------------------------------------------------------------

s1_g1 <-
  ggplot(r1, 
         aes(x = CAT_ANO, 
             y = Total_Criativos)) +
  geom_area(fill = cores$AZUL_CLARO,
            alpha = 0.4) + 
  geom_point(
    size = 1,
    pch = 21, 
    fill = cores$AZUL_ESCURO,
    color = cores$AZUL_ESCURO, 
    stroke = 1
  ) +
  geom_text(
    aes(
      label = 
      format(
        Total_Criativos, 
        big.mark = ".",
        decimal.mark = ",")
      ),
    vjust = -1,
    size = ifelse(r1$CAT_ANO == min(r1$CAT_ANO) | 
                    r1$CAT_ANO == max(r1$CAT_ANO), 5, 3), # Tamanho do texto.
    family = fonte_corpo, 
    color = cores$AZUL_ESCURO 
  ) +
  theme_minimal(base_size = 16) +
  theme(
    legend.position = "none"
    ) + 
  labs(
    x = "",
    y = "",
    subtitle = "Espírito Santo, 2012 - 2025", 
    title = "Evolução do número de ocupados por ano"
  ) +
  scale_x_continuous(
    limits = c(2011, 2025.8),
    expand = c(0, 0), 
    breaks = 2012:2025
  ) +
  scale_y_continuous(
    breaks = seq(0, 275000, 25000), 
    limits = c(0, 275000),
    position = "right",
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ","
    ),
  ) +
  theme(
    panel.grid.major.y = element_line(color = "#A8BAC4"),
    panel.grid.minor.x = element_blank(),
    panel.grid = element_blank(),
    plot.title = element_markdown(
      size = tam_fonte, 
      family = fonte_titulo
    ),
    plot.subtitle = element_markdown(
      size = tam_fonte,
      family = fonte_corpo
    ),
    axis.ticks.length.x = unit(5, "mm"),
    axis.line.x.bottom = element_line(color = "black"),
  )

s1_g1
# saída -------------------------------------------------------------------

ggsave(
  file = "2025/graficos_2025/saidas/g1-ocupacao/s1_g1.svg",
  plot = s1_g1,
  width = largura_grafico,
  height = altura_grafico
)
