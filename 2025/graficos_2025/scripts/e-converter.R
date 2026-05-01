library(rsvg)
library(magick)

svg_files_1 <- list.files(path = "2025/graficos_2025/saidas/g1-ocupacao/", pattern = "\\.svg$", full.names = TRUE)
svg_files_2 <- list.files(path = "2025/graficos_2025/saidas/g2-rendimento/", pattern = "\\.svg$", full.names = TRUE)
svg_files_3 <- list.files(path = "2025/graficos_2025/saidas/g3-formalidade/", pattern = "\\.svg$", full.names = TRUE)


for (file in svg_files_1) {
  png_file <- sub("\\.svg$", ".png", file)  # Define o nome do arquivo PNG
  bitmap <- image_read(rsvg(file))          # Converte SVG para bitmap
  image_write(bitmap, path = png_file, format = "png")  # Salva como PNG
}

for (file in svg_files_2) {
  png_file <- sub("\\.svg$", ".png", file)  # Define o nome do arquivo PNG
  bitmap <- image_read(rsvg(file))          # Converte SVG para bitmap
  image_write(bitmap, path = png_file, format = "png")  # Salva como PNG
}

for (file in svg_files_3) {
  png_file <- sub("\\.svg$", ".png", file)  # Define o nome do arquivo PNG
  bitmap <- image_read(rsvg(file))          # Converte SVG para bitmap
  image_write(bitmap, path = png_file, format = "png")  # Salva como PNG
}
