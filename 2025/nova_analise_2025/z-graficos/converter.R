# converção ---------------------------------------------------------------

library(rsvg)
library(magick)

svg_files_1 <- list.files(path = "2025/nova_analise_2025/z-graficos/", pattern = "\\.svg$", full.names = TRUE)
for (file in svg_files_1) {
  png_file <- sub("\\.svg$", ".png", file)  # Define o nome do arquivo PNG
  bitmap <- image_read(rsvg(file))          # Converte SVG para bitmap
  image_write(bitmap, path = png_file, format = "png")  # Salva como PNG
}

