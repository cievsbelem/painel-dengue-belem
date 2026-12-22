# Gera www/card_compartilhamento.png (1200x630), a capa do link do painel.
suppressPackageStartupMessages({ library(sf); library(png); library(ragg); library(grid) })
fonte <- if (.Platform$OS.type == "windows") "Segoe UI" else "Inter"
bairros <- st_read("bairros_belem.geojson", quiet = TRUE)
bairros <- st_make_valid(bairros)
logo <- readPNG("img/logo_prefeitura_belem.png")
agg_png("www/card_compartilhamento.png", width = 1200, height = 630, res = 72, background = "#0F172A")
grid.newpage()
g <- rasterGrob(matrix(colorRampPalette(c("#0000A1", "#0F172A"))(200), nrow = 1), width = unit(1, "npc"), height = unit(1, "npc"), interpolate = TRUE)
grid.draw(g)
grid.rect(x = 0, y = 0, width = 1, height = unit(8, "pt"), just = c("left", "bottom"), gp = gpar(fill = "#3B82F6", col = NA))
pushViewport(viewport(x = 0.80, y = 0.50, width = 0.38, height = 0.92))
bb <- st_bbox(bairros)
asp <- (bb$ymax - bb$ymin) / (bb$xmax - bb$xmin)
pushViewport(viewport(width = unit(min(1, 1 / asp), "snpc"), height = unit(min(1, asp), "snpc")))
cores <- colorRampPalette(c("#FDE68A", "#F59E0B", "#EA580C"))(9)
set.seed(7)
for (i in seq_len(nrow(bairros))) {
  geom <- st_geometry(bairros)[[i]]
  polys <- if (inherits(geom, "MULTIPOLYGON")) unclass(geom) else list(unclass(geom))
  for (p in polys) {
    xy <- p[[1]]
    grid.polygon(x = (xy[, 1] - bb$xmin) / (bb$xmax - bb$xmin), y = (xy[, 2] - bb$ymin) / (bb$ymax - bb$ymin), gp = gpar(fill = sample(cores, 1), col = "#0F172A", lwd = 0.8))
  }
}
popViewport(2)
grid.raster(logo, x = unit(70, "pt"), y = unit(630 - 70, "pt"), height = unit(84, "pt"), just = c("left", "top"))
grid.text("PAINEL EPIDEMIOLÓGICO", x = unit(70, "pt"), y = unit(630 - 245, "pt"), just = "left", gp = gpar(fontfamily = fonte, fontface = "bold", fontsize = 50, col = "#FFFFFF"))
grid.text("DA DENGUE", x = unit(70, "pt"), y = unit(630 - 310, "pt"), just = "left", gp = gpar(fontfamily = fonte, fontface = "bold", fontsize = 64, col = "#FBBF24"))
grid.text("Belém / PA", x = unit(72, "pt"), y = unit(630 - 370, "pt"), just = "left", gp = gpar(fontfamily = fonte, fontsize = 30, col = "#E2E8F0"))
grid.text("Casos prováveis • Incidência • Canal endêmico • Mapa por bairro", x = unit(72, "pt"), y = unit(630 - 440, "pt"), just = "left", gp = gpar(fontfamily = fonte, fontsize = 21, col = "#93C5FD"))
grid.text("CIEVS  •  Secretaria Municipal de Saúde (SESMA)  •  Fonte: SINAN", x = unit(72, "pt"), y = unit(60, "pt"), just = "left", gp = gpar(fontfamily = fonte, fontface = "bold", fontsize = 18, col = "#CBD5E1"))
invisible(dev.off())
cat("OK: www/card_compartilhamento.png\n")
