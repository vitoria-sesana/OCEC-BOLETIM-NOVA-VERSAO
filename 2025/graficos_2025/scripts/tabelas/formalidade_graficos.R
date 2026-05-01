source(file = "R/tabelas/taxas_formalidade.R")

# 18 ----------------------------------------------------------------------

tab_18[, CAT_SEG_ATIV_AGRUP := 
         reorder(CAT_SEG_ATIV_AGRUP, 
                                      ifelse(CAT_TRAB_FORMAL == "Formal", TAXA, NA), 
                                      na.rm = TRUE)]

tab_18[, CAT_TRAB_FORMAL := 
         factor(CAT_TRAB_FORMAL, 
                levels = c("Informal", "Formal"))]

ggplot(tab_18, aes(x = TAXA, 
               y = CAT_SEG_ATIV_AGRUP, fill = CAT_TRAB_FORMAL)
) + # Reordena as categorias de acordo com percent
  geom_col(width = 0.6, color = cores$CINZA_ESCURO) + 
  scale_fill_manual(
    values = c(cores$AZUL_ESCURO, cores$CINZA_ESCURO),
    breaks = c("Formal", "Informal")
  ) +
  scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 10),  # Percentuais no eixo Y
    expand = c(0, 0)
  ) +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text.y = element_text(family = fonte_corpo, colour = cores$PRETO),
    axis.text.x = element_text(family = fonte_corpo, colour = cores$PRETO), 
    axis.ticks.x = element_blank(),  
    legend.title = element_blank(), 
    legend.text = element_text(family = fonte_corpo, size = 14), 
  ) +
  geom_text(
    aes(label = paste0(TAXA, "%")),  # Adiciona rótulos com os percentuais
    position = position_stack(vjust = 0.5),  # Posiciona os rótulos no centro das divisões da barra
    color = "white",
    size = 5,
    family = fonte_corpo
  ) +
  labs(
    title = "Taxa de formalidade e informalidade dos ocupados no setor criativo - %",
    subtitle = "Espírito Santo - 2025"
  ) +
  theme(
    plot.title = element_text(
      family = fonte_titulo,
      size = tam_fonte,
      colour = cores$PRETO
    ),
    plot.subtitle = element_text(
      family = fonte_corpo,
      color = cores$PRETO,
      size = tam_fonte - 2
    )
  )


# 20 ----------------------------------------------------------------------
tab_z4 <- tab_z4 %>%
  mutate(CAT_COR_RACA_AGRUP = reorder(CAT_COR_RACA_AGRUP, 
                                      ifelse(CAT_TRAB_FORMAL == "Formal", TAXA, NA), 
                                      na.rm = TRUE),
         CAT_TRAB_FORMAL = factor(CAT_TRAB_FORMAL, levels = c("Informal", "Formal")))






# 22 ----------------------------------------------------------------------

tab_z6 %>%
  mutate(CAT_INSTRUCAO = reorder(CAT_INSTRUCAO, 
                                      ifelse(CAT_TRAB_FORMAL == "Formal", TAXA, NA), 
                                      na.rm = TRUE),
         CAT_TRAB_FORMAL = factor(CAT_TRAB_FORMAL, levels = c("Informal", "Formal")))


ggplot(tab_z6, aes(x = TAXA, 
                   y = CAT_INSTRUCAO , fill = CAT_TRAB_FORMAL)
) + # Reordena as categorias de acordo com percent
  geom_col(width = 0.6, color = cores$CINZA_ESCURO) + 
  scale_fill_manual(
    values = c(cores$AZUL_ESCURO, cores$CINZA_ESCURO),
    breaks = c("Formal", "Informal")
  ) +
  scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 10),  # Percentuais no eixo Y
    expand = c(0, 0)
  ) +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text.y = element_text(family = fonte_corpo, colour = cores$PRETO),
    axis.text.x = element_text(family = fonte_corpo, colour = cores$PRETO), 
    axis.ticks.x = element_blank(),  
    legend.title = element_blank(), 
    legend.text = element_text(family = fonte_corpo, size = 14), 
  ) +
  geom_text(
    aes(label = paste0(TAXA, "%")),  # Adiciona rótulos com os percentuais
    position = position_stack(vjust = 0.5),  # Posiciona os rótulos no centro das divisões da barra
    color = "white",
    size = 5,
    family = fonte_corpo
  ) +
  labs(
    title = "Taxa de formalidade e informalidade no setor criativo - %",
    subtitle = "Espírito Santo - cor ou raça - 2025"
  ) +
  theme(
    plot.title = element_text(
      family = fonte_titulo,
      size = tam_fonte,
      colour = cores$PRETO
    ),
    plot.subtitle = element_text(
      family = fonte_corpo,
      color = cores$PRETO,
      size = tam_fonte - 2
    )
  )


# 23 ----------------------------------------------------------------------

tab_23 <- tab_23 %>%
  mutate(CAT_POSICAO_OCUPACAO_AGREG  = reorder(CAT_POSICAO_OCUPACAO_AGREG , 
                                 ifelse(CAT_TRAB_FORMAL == "Formal", TAXA, NA), 
                                 na.rm = TRUE),
         CAT_TRAB_FORMAL = factor(CAT_TRAB_FORMAL, levels = c("Informal", "Formal")))


ggplot(tab_23, aes(x = TAXA, 
                   y = CAT_POSICAO_OCUPACAO_AGREG  , fill = CAT_TRAB_FORMAL)
) + # Reordena as categorias de acordo com percent
  geom_col(width = 0.6, color = cores$CINZA_ESCURO) + 
  scale_fill_manual(
    values = c(cores$AZUL_ESCURO, cores$CINZA_ESCURO),
    breaks = c("Formal", "Informal")
  ) +
  scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 10),  # Percentuais no eixo Y
    expand = c(0, 0)
  ) +
  theme_minimal() +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text.y = element_text(family = fonte_corpo, colour = cores$PRETO),
    axis.text.x = element_text(family = fonte_corpo, colour = cores$PRETO), 
    axis.ticks.x = element_blank(),  
    legend.title = element_blank(), 
    legend.text = element_text(family = fonte_corpo, size = 14), 
  ) +
  geom_text(
    aes(label = paste0(TAXA, "%")),  # Adiciona rótulos com os percentuais
    position = position_stack(vjust = 0.5),  # Posiciona os rótulos no centro das divisões da barra
    color = "white",
    size = 5,
    family = fonte_corpo
  ) +
  labs(
    title = "Taxa de formalidade e informalidade no setor criativo - %",
    subtitle = "Espírito Santo - posição de ocupação - 2025"
  ) +
  theme(
    plot.title = element_text(
      family = fonte_titulo,
      size = tam_fonte,
      colour = cores$PRETO
    ),
    plot.subtitle = element_text(
      family = fonte_corpo,
      color = cores$PRETO,
      size = tam_fonte - 2
    )
  )



# donut -------------------------------------------------------------------

# Obter categorias únicas
categorias <- unique(tab_23$CAT_POSICAO_OCUPACAO_AGREG)

# Configurar layout para múltiplos gráficos
par(mfrow = c(Hmisc::ceil(length(categorias) / 2), 2))  # Organiza em 2 colunas

plots <- list()
# Loop para criar gráficos
for (cat in categorias) {
  # Filtrar dados para a categoria atual
  dados_cat <- tab_23[tab_23$CAT_POSICAO_OCUPACAO_AGREG  == cat, ]
  
  # Calcular frações, limites superior e inferior para o gráfico
  dados_cat$fraction <- dados_cat$TAXA / sum(dados_cat$TAXA)
  dados_cat$ymax <- cumsum(dados_cat$fraction)
  dados_cat$ymin <- c(0, head(dados_cat$ymax, n = -1))
  
  # Criar gráfico de rosca
  p <- ggplot(dados_cat, aes(
    ymax = ymax, ymin = ymin, xmax = 4, xmin = 3, fill = CAT_TRAB_FORMAL
  )) +
    geom_rect() +
    coord_polar(theta = "y") + # Transformar em gráfico polar
    xlim(c(2, 4)) + # Definir a largura do anel
    scale_fill_manual(
      values = c(cores$AZUL_ESCURO, cores$CINZA_ESCURO),
      breaks = c("Formal", "Informal")
    ) +
    labs(
      title = paste("Posição de Ocupação:", cat),
      fill = "Trabalho Formal"
    ) +
    theme_void() + # Remover detalhes desnecessários
    theme(
      plot.title = element_text(
        family = fonte_titulo, size = 16, colour = cores$PRETO, hjust = 0.5
      )
    )
  
  print(p) 
}

library(ggplot2)
library(egg) # Certifique-se de instalar o pacote egg com install.packages("egg")

# Lista para armazenar os gráficos
plots <- list()

# Loop para criar gráficos
for (cat in categorias) {
  # Filtrar dados para a categoria atual
  dados_cat <- tab_23[tab_23$CAT_POSICAO_OCUPACAO_AGREG == cat, ]
  
  # Calcular frações, limites superior e inferior para o gráfico
  dados_cat$fraction <- dados_cat$TAXA / sum(dados_cat$TAXA)
  dados_cat$ymax <- cumsum(dados_cat$fraction)
  dados_cat$ymin <- c(0, head(dados_cat$ymax, n = -1))
  
  # Criar gráfico de rosca
  p <- ggplot(dados_cat, aes(
    ymax = ymax, ymin = ymin, xmax = 4, xmin = 3, fill = CAT_TRAB_FORMAL
  )) +
    geom_rect() +
    coord_polar(theta = "y") + # Transformar em gráfico polar
    xlim(c(2, 4)) + # Definir a largura do anel
    scale_fill_manual(
      values = c(cores$AZUL_ESCURO, cores$CINZA_ESCURO),
      breaks = c("Formal", "Informal")
    ) +
    labs(
      title = paste("Posição de Ocupação:", cat),
      fill = "Trabalho Formal"
    ) +
    theme_void() + # Remover detalhes desnecessários
    theme(
      plot.title = element_text(
        family = fonte_titulo, size = 16, colour = cores$PRETO, hjust = 0.5
      )
    )
  
  # Adicionar o gráfico à lista
  plots[[cat]] <- p
}

# Combinar todos os gráficos em uma única página usando egg::ggarrange
final_plot <- ggarrange(plots = plots, ncol = 2, nrow = ceiling(length(plots) / 2))

# Exibir o gráfico combinado
print(final_plot)
