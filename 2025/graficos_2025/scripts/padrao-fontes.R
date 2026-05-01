# Leitura das fontes a serem utilizadas nos gráficos
# Responsável: Vitória Sesana


# bibliotecas -------------------------------------------------------------
# install.packages("showtext")
# install.packages("sysfonts")
library(showtext)
library(sysfonts)

# Degular Display Bold ----------------------------------------------------
font_add(family = "Degular Display Bold", 
         regular = "2025/graficos_2025/fontes/degular-font-family/DegularDisplay-Bold.otf")
showtext_auto()
font_families()

# Karla Type --------------------------------------------------------------
font_add(family = "Karla Regular", 
         regular = "2025/graficos_2025/fontes/karla2/static/Karla-Regular.ttf")
showtext_auto()
font_families()

