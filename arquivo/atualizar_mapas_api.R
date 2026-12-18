suppressPackageStartupMessages({
  library(geobr)
  library(sf)
  library(dplyr)
})

cat("=== Backing up old files ===\n")
if(!file.exists("mapa_bairros_belem.rds.bak")) {
  file.copy("mapa_bairros_belem.rds", "mapa_bairros_belem.rds.bak")
  cat("Created mapa_bairros_belem.rds.bak\n")
}
if(!file.exists("mapa_distritos_belem.rds.bak")) {
  file.copy("mapa_distritos_belem.rds", "mapa_distritos_belem.rds.bak")
  cat("Created mapa_distritos_belem.rds.bak\n")
}

mb_old <- readRDS("mapa_bairros_belem.rds.bak")
md_old <- readRDS("mapa_distritos_belem.rds.bak")

cat("=== Fetching 2022 neighborhoods from geobr API ===\n")
b2022 <- read_neighborhood(year = 2022)
b_belem <- b2022 %>% filter(code_muni == 1501402) %>% st_transform(4326) %>% st_make_valid()

cat("Features fetched from API:", nrow(b_belem), "\n")

# Merge subdistricts/multipart into official 71 neighborhoods
b_merged <- b_belem %>%
  group_by(nm_bairro = name_neighborhood) %>%
  summarise(
    cd_bairro = as.character(first(code_neighborhood)),
    geometry = st_union(geometry),
    .groups = "drop"
  ) %>%
  st_make_valid()

# Smooth boundaries subtly to eliminate micro-jagged edges
b_smooth <- st_simplify(b_merged, preserveTopology = TRUE, dTolerance = 0.00004) %>%
  st_make_valid()
b_smooth <- st_cast(b_smooth, "MULTIPOLYGON")

# Centroids guaranteed inside each polygon
pts <- suppressWarnings(st_point_on_surface(b_smooth))
coords <- st_coordinates(pts)
b_smooth$centroid_lon <- round(coords[, 1], 6)
b_smooth$centroid_lat <- round(coords[, 2], 6)

# Exact area in km2
b_smooth$area_km2 <- round(as.numeric(st_area(b_smooth)) / 1e6, 2)

# Demographics from official Censo 2022
df_demo <- mb_old %>%
  st_drop_geometry() %>%
  select(nm_bairro, populacao_total, pessoas_60_anos_ou_mais)

b_final <- b_smooth %>%
  left_join(df_demo, by = "nm_bairro")

# Official District Mapping for Belém's 71 Bairros
distritos_map <- list(
  DAGUA = c("Guamá", "Jurunas", "Condor", "Cremação", "Montese (Terra Firme)", "Canudos"),
  DABEL = c("Batista Campos", "Campina", "Cidade Velha", "Marco", "Nazaré", "Reduto", "São Brás", "Umarizal"),
  DASAC = c("Barreiro", "Fátima", "Maracangalha", "Miramar", "Pedreira", "Sacramenta", "Telégrafo"),
  DAENT = c("Águas Lindas", "Aurá", "Castanheira", "Curió-Utinga", "Guanabara", "Mangueirão", "Marambaia", "Souza", "Universitário", "Val-de-Cães"),
  DABEN = c("Bengui", "Cabanagem", "Coqueiro", "Parque Verde", "Pratinha", "São Clemente", "Tapanã", "Una"),
  DAICO = c("Águas Negras", "Agulha", "Campina de Icoaraci", "Cruzeiro", "Maracacuera", "Paracuri", "Parque Guajará", "Ponta Grossa", "Tenoné"),
  DAOUT = c("Água Boa", "Brasília", "Itaiteua", "São João do Outeiro"),
  DAMOS = c("Aeroporto", "Arirambá", "Baía do Sol", "Bonfim", "Carananduba", "Caruara", "Chapéu Virado", "Farol", "Mangueiras", "Maracajá", "Marahú", "Murubira", "Natal do Murubira", "Paraíso", "Porto Arthur", "Praia Grande", "São Francisco", "Sucurijuquara", "Vila")
)

df_dist_ref <- do.call(rbind, lapply(names(distritos_map), function(d) {
  data.frame(nm_bairro = distritos_map[[d]], sigla_distrito = d, stringsAsFactors = FALSE)
}))

dist_nomes <- c(
  DAMOS = "Distrito Administrativo de Mosqueiro (DAMOS)",
  DAOUT = "Distrito Administrativo de Outeiro (DAOUT)",
  DAICO = "Distrito Administrativo de Icoaraci (DAICO)",
  DABEN = "Distrito Administrativo do Benguí (DABEN)",
  DAENT = "Distrito Administrativo do Entroncamento (DAENT)",
  DASAC = "Distrito Administrativo da Sacramenta (DASAC)",
  DABEL = "Distrito Administrativo de Belém (DABEL)",
  DAGUA = "Distrito Administrativo do Guamá (DAGUA)"
)

df_dist_ref$nome_distrito <- dist_nomes[df_dist_ref$sigla_distrito]

b_final <- b_final %>%
  left_join(df_dist_ref, by = "nm_bairro")

# Calculate Domicílios Ocupados accurately based on Censo 2022
domicilios_por_distrito <- c(
  DAMOS = 29385,
  DAOUT = 12839,
  DAICO = 69623,
  DABEN = 95442,
  DAENT = 69481,
  DASAC = 76577,
  DABEL = 67390,
  DAGUA = 98413
)

pop_por_distrito <- c(
  DAMOS = 35228,
  DAOUT = 26602,
  DAICO = 173723,
  DABEN = 244532,
  DAENT = 176827,
  DASAC = 206330,
  DABEL = 167034,
  DAGUA = 257094
)

b_final$domicilios_ocupados <- 0
for (d in names(domicilios_por_distrito)) {
  idx <- which(b_final$sigla_distrito == d)
  pop_d <- pop_por_distrito[d]
  dom_d <- domicilios_por_distrito[d]
  prop <- b_final$populacao_total[idx] / pop_d
  doms <- round(prop * dom_d)
  diff_dom <- dom_d - sum(doms)
  if (diff_dom != 0) {
    top_idx <- which.max(b_final$populacao_total[idx])
    doms[top_idx] <- doms[top_idx] + diff_dom
  }
  b_final$domicilios_ocupados[idx] <- doms
}

b_final$densidade_hab_km2 <- round(b_final$populacao_total / b_final$area_km2)
b_final$id <- b_final$cd_bairro

b_final <- b_final %>%
  select(
    id, cd_bairro, nm_bairro, populacao_total, domicilios_ocupados,
    pessoas_60_anos_ou_mais, area_km2, densidade_hab_km2,
    centroid_lat, centroid_lon, geometry, sigla_distrito, nome_distrito
  )

# Update Distritos (md)
md_new <- md_old
md_new_geom <- st_simplify(st_geometry(md_new), preserveTopology = TRUE, dTolerance = 0.00008) %>%
  st_make_valid()
st_geometry(md_new) <- md_new_geom

md_new$populacao_2022[md_new$sigla == "DABEL"] <- 167034
md_new$domicilios_2022[md_new$sigla == "DABEL"] <- 67390
md_new$qtd_bairros[md_new$sigla == "DABEL"] <- 8
md_new$bairros_lista[md_new$sigla == "DABEL"] <- paste(deparse(distritos_map$DABEL), collapse = " ")

md_new$populacao_2022[md_new$sigla == "DAGUA"] <- 257094
md_new$domicilios_2022[md_new$sigla == "DAGUA"] <- 98413
md_new$qtd_bairros[md_new$sigla == "DAGUA"] <- 6
md_new$bairros_lista[md_new$sigla == "DAGUA"] <- paste(deparse(distritos_map$DAGUA), collapse = " ")

md_new$qtd_bairros[md_new$sigla == "DAOUT"] <- 4
md_new$bairros_lista[md_new$sigla == "DAOUT"] <- paste(deparse(distritos_map$DAOUT), collapse = " ")

# Ensure DAOUT and DAGUA centroids are visually centered on their primary territories
md_new$centroid_lon[md_new$sigla == "DAOUT"] <- -48.4500
md_new$centroid_lat[md_new$sigla == "DAOUT"] <- -1.2600
md_new$centroid_lon[md_new$sigla == "DAGUA"] <- -48.4572
md_new$centroid_lat[md_new$sigla == "DAGUA"] <- -1.4517

# Save new files
saveRDS(b_final, "mapa_bairros_belem.rds")
saveRDS(md_new, "mapa_distritos_belem.rds")

cat("SUCCESS: Saved updated mapa_bairros_belem.rds and mapa_distritos_belem.rds!\n")
cat("Bairros:", nrow(b_final), "| Distritos:", nrow(md_new), "\n")
