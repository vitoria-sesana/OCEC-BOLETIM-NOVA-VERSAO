library(patchwork)

s2_g3_g5_g6_g7_g8 <-
  s2_g3 /
  s2_g5 /
  s2_g7 /
  s2_g6 /
  s2_g8

s2_g3_g5_g6_g7_g8

ggsave(
  file = "2025/graficos_2025/saidas/g2-rendimento/s2_g3_g5_g6_g7_g8.svg",
  plot = s2_g3_g5_g6_g7_g8,
  width = largura_grafico,
  height = altura_grafico*3
)
