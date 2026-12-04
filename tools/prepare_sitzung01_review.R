# Abbildungen und fachliche Prüfung für den getrennten Entwurf von Sitzung 1.
# Aus dem Repository-Hauptverzeichnis ausführen.
library(sf)
library(terra)
ziel <- "assets/sitzung01"
dir.create(ziel, recursive = TRUE, showWarnings = FALSE)
alt <- st_read("data/block1_beispiel/burgwald_hull.GPKG", quiet = TRUE)
metrisch <- st_transform(alt, 25832)
ecken <- vapply(st_geometry(alt), function(g) nrow(unique(st_coordinates(g)[, 1:2, drop = FALSE])), integer(1))
pruefung <- data.frame(id = alt$id, geometrie = as.character(st_geometry_type(alt)),
                        gueltig = st_is_valid(alt),
                        grund = st_is_valid(alt, reason = TRUE),
                        unterschiedliche_koordinaten = ecken,
                        flaeche_m2 = as.numeric(st_area(metrisch)))
stopifnot(nrow(pruefung) == 40, all(!pruefung$gueltig), all(ecken == 1), all(pruefung$flaeche_m2 == 0))
write.csv(pruefung, file.path(ziel, "pruefung_altdatei.csv"), row.names = FALSE)
aoi <- st_read("data/block1_beispiel/aoi.gpkg", quiet = TRUE) |> st_transform(32632)
stopifnot(nrow(aoi) == 1, all(st_is_valid(aoi)), as.numeric(st_area(aoi)) > 0)
p100 <- st_buffer(aoi, 100)
p500 <- st_buffer(aoi, 500)
flaechen <- data.frame(puffer_m = c(0, 100, 500),
                        flaeche_km2 = vapply(list(aoi, p100, p500), function(g) as.numeric(st_area(g))/1e6, numeric(1)))
flaechen$zusaetzlich_km2 <- flaechen$flaeche_km2 - flaechen$flaeche_km2[1]
write.csv(flaechen, file.path(ziel, "flaechen.csv"), row.names = FALSE)

bild <- rast("data/block1_beispiel/sentinel/s2_2018-06-29.tif")
rgb <- clamp(bild[[c(3, 2, 1)]], 0, 0.2)
png(file.path(ziel, "untersuchungsgebiet.png"), width = 1600, height = 1200, res = 180)
plotRGB(rgb, r = 1, g = 2, b = 3, scale = 0.2, stretch = NULL, axes = FALSE,
        mar = c(1, 1, 3, 1), main = "Burgwald-Ausschnitt · Sentinel-2 · 29.06.2018")
plot(vect(aoi), add = TRUE, border = "#FFFFFF", lwd = 3, col = NA)
plot(vect(aoi), add = TRUE, border = "#111111", lwd = 1, col = NA)
bb <- st_bbox(aoi)
x0 <- unname(bb["xmin"]) + 300; y0 <- unname(bb["ymin"]) + 250
segments(x0, y0, x0 + 1000, y0, lwd = 5, col = "white")
segments(x0, y0, x0 + 1000, y0, lwd = 2, col = "black")
text(x0 + 500, y0 + 110, "1 km", col = "white", font = 2, cex = 0.85)
text(unname(bb["xmax"]) - 150, unname(bb["ymax"]) - 200, "N ↑", col = "white", cex = 1.2)
dev.off()

grenzen <- st_bbox(p500)
png(file.path(ziel, "puffervergleich.png"), width = 2000, height = 1100, res = 200)
layout(matrix(c(1, 2, 3, 3), nrow = 2, byrow = TRUE), heights = c(1, 0.12))
par(mar = c(4, 4, 3, 1))
for (i in seq_along(list(p100, p500))) {
  p <- list(p100, p500)[[i]]
  plot(st_geometry(p), col = "#D6EAF8", border = "#0077BB", axes = FALSE,
       xlim = grenzen[c("xmin", "xmax")], ylim = grenzen[c("ymin", "ymax")],
       main = paste(c(100, 500)[i], "m Puffer"), xaxs = "i", yaxs = "i")
  plot(st_geometry(aoi), col = "#228833", border = "#12551D", add = TRUE)
  axis(1, at = seq(483000, 489000, 1000), labels = seq(483, 489), cex.axis = 0.85)
  axis(2, at = seq(5642000, 5647000, 1000), labels = seq(5642, 5647), las = 1, cex.axis = 0.85)
  mtext("UTM-Ostwert (km)", 1, line = 2.8)
  mtext("UTM-Nordwert (km)", 2, line = 2.8)
}
par(mar = c(0, 0, 0, 0)); plot.new()
legend("center", c("Untersuchungsgebiet", "Gepuffertes Gebiet"),
       fill = c("#228833", "#D6EAF8"), bty = "n", horiz = TRUE, cex = 0.8)
dev.off()
cat("Altdatei geprüft; gültige AOI verwendet. Flächen:\n")
print(flaechen)
