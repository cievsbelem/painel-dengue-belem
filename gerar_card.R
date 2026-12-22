# Gera www/card_compartilhamento.png (1200x630), a capa do link do painel.
suppressPackageStartupMessages({ library(png); library(ragg); library(grid) })
fonte <- if (.Platform$OS.type == "windows") "Segoe UI" else "Inter"
logo <- readPNG("img/logo_prefeitura_belem.png")

# Aedes aegypti: desenho vetorial da capa antiga, recortado e com fundo transparente
antigo <- readPNG("arquivo/card_compartilhamento_antigo.png")[105:525, 760:1190, 1:3]
fundo <- c(10, 25, 36) / 255
dist <- sqrt((antigo[, , 1] - fundo[1])^2 + (antigo[, , 2] - fundo[2])^2 + (antigo[, , 3] - fundo[3])^2)
alfa <- dist; alfa[] <- pmin(1, pmax(0, (dist - 0.08) / 0.35))
aedes <- array(0, dim = c(dim(alfa), 4))
aedes[, , 1] <- 34 / 255; aedes[, , 2] <- 209 / 255; aedes[, , 3] <- 236 / 255; aedes[, , 4] <- alfa

agg_png("www/card_compartilhamento.png", width = 1200, height = 630, res = 72, background = "#0F172A")
grid.newpage()
grid.draw(rasterGrob(matrix(colorRampPalette(c("#0000A1", "#0F172A"))(200), nrow = 1),
                     width = unit(1, "npc"), height = unit(1, "npc"), interpolate = TRUE))
grid.rect(x = 0, y = 0, width = 1, height = unit(8, "pt"), just = c("left", "bottom"),
          gp = gpar(fill = "#3B82F6", col = NA))
grid.raster(aedes, x = unit(955, "pt"), y = unit(320, "pt"), height = unit(450, "pt"))
grid.raster(logo, x = unit(70, "pt"), y = unit(630 - 70, "pt"), height = unit(84, "pt"), just = c("left", "top"))
grid.text("PAINEL EPIDEMIOLÓGICO", x = unit(70, "pt"), y = unit(630 - 245, "pt"), just = "left",
          gp = gpar(fontfamily = fonte, fontface = "bold", fontsize = 50, col = "#FFFFFF"))
grid.text("DA DENGUE", x = unit(70, "pt"), y = unit(630 - 310, "pt"), just = "left",
          gp = gpar(fontfamily = fonte, fontface = "bold", fontsize = 64, col = "#FBBF24"))
grid.text("Belém / PA", x = unit(72, "pt"), y = unit(630 - 370, "pt"), just = "left",
          gp = gpar(fontfamily = fonte, fontsize = 30, col = "#E2E8F0"))
grid.text("CIEVS Belém  •  Secretaria Municipal de Saúde (SESMA)  •  Fonte: SINAN",
          x = unit(72, "pt"), y = unit(630 - 435, "pt"), just = "left",
          gp = gpar(fontfamily = fonte, fontface = "bold", fontsize = 18, col = "#CBD5E1"))
invisible(dev.off())
cat("OK: www/card_compartilhamento.png\n")
