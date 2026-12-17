# WS04: Waldanteil und Waldranddichte in festen Fenstern messen und regionalisieren.
library(terra)
library(sf)
library(landscapemetrics)
library(supercells)

fenster_m <- 250L
segmentzahl <- 9L
ziel <- file.path("output/landschaftsregionen", paste0(fenster_m, "m"))
dir.create(ziel, recursive = TRUE, showWarnings = FALSE)

gitter <- rast("output/ndvi_reihe.tif")[[1]]
aoi <- project(vect("data/aoi.gpkg"), crs(gitter))
clc <- project(vect("data/clc5_2018.gpkg"), crs(gitter))
stopifnot(!is.lonlat(gitter), all(res(gitter) == 10), fenster_m %% 10 == 0,
          is.numeric(clc$clc18), !anyNA(clc$clc18),
          all(clc$clc18 == round(clc$clc18) & clc$clc18 >= 111 & clc$clc18 <= 523))
innen <- rasterize(aoi, gitter, field = 1)
klassen <- mask(rasterize(clc, gitter, field = "clc18"), innen)
stopifnot(!any(is.na(values(klassen)) & !is.na(values(innen))))
writeRaster(klassen, file.path(ziel, "clc5.tif"), overwrite = TRUE)
wald <- ifel(klassen %in% 311:313, 1, 0)
wald <- mask(wald, klassen)

# Nur vollständige Fenster gleicher Fläche vergleichen. Echte NoData bleiben leer.
faktor <- fenster_m / res(gitter)[1]
voll <- aggregate(!is.na(klassen), fact = faktor, fun = "sum") == faktor^2
fenster <- setValues(voll, ifelse(values(voll) == 1, seq_len(ncell(voll)), NA))
names(fenster) <- "fenster_id"
ids <- which(values(voll) == 1)
if (length(ids) < segmentzahl * 4) stop("Zu wenige vollständige Fenster für die Segmentzahl.")
xy <- xyFromCell(fenster, ids)

# ED zählt die innere gemeinsame Kante von Wald und Nichtwald in m/ha.
# Bei nur einer Klasse hat das Fenster keine solche Kante.
kennwerte <- lapply(seq_along(ids), function(i) {
  x <- xy[i, 1]
  y <- xy[i, 2]
  k <- fenster_m / 2
  teil <- crop(wald, ext(x-k, x+k, y-k, y+k))
  data.frame(fenster_id = ids[i], waldanteil = mean(values(teil)),
             ed_m_ha = lsm_l_ed(teil, count_boundary = FALSE, directions = 4)$value)
})
tab <- do.call(rbind, kennwerte)
stopifnot(all(is.finite(tab$ed_m_ha)))
write.csv(tab, file.path(ziel, "fenster_kennwerte.csv"), row.names = FALSE)
flaechen <- merge(as.polygons(fenster, aggregate = FALSE), tab, by = "fenster_id")
writeVector(flaechen, file.path(ziel, "fenster.gpkg"), overwrite = TRUE)

# Anteile und Kantendichte z-standardisieren. Gleiche Gewichtung beider
# Merkmale; Klassencodes gehen nicht als Zahlenwerte in die Distanz ein.
merkmale <- c(fenster, fenster)
names(merkmale) <- c("waldanteil_z", "ed_z")
werte <- matrix(NA_real_, nrow = ncell(fenster), ncol = 2)
features <- tab[c("waldanteil", "ed_m_ha")]
if (any(vapply(features, sd, numeric(1)) == 0)) stop("Ein Landschaftsmerkmal ist konstant.")
werte[ids, ] <- scale(features)
values(merkmale) <- werte
for (variante in c("anteil", "anteil_und_rand")) {
  x <- if (variante == "anteil") merkmale[[1]] else merkmale
  # Leere Rasterränder entfernen, damit Startzentren im Datenbereich liegen.
  # Rasterweite und Lage der gültigen Zellen bleiben erhalten.
  segmente <- supercells(trim(x), k = segmentzahl, compactness = 0.1)
  segmente$region_id <- seq_len(nrow(segmente))
  # Auf dem Fenstergitter speichern und genau dort die Abdeckung kontrollieren.
  regionen <- mask(rasterize(vect(segmente), fenster, field = "region_id"), fenster)
  names(regionen) <- "region_id"
  if (anyNA(values(regionen)[ids])) stop("Regionen decken nicht alle vollständigen Fenster ab.")
  writeRaster(regionen, file.path(ziel, paste0(variante, "_ids.tif")), overwrite = TRUE)
  writeVector(as.polygons(regionen, aggregate = TRUE),
              file.path(ziel, paste0(variante, ".gpkg")), overwrite = TRUE)
}
writeRaster(fenster, file.path(ziel, "fenster_ids.tif"), overwrite = TRUE)
writeLines(capture.output(sessionInfo()), file.path(ziel, "sessionInfo.txt"))
cat(length(ids), "vollständige Fenster mit", fenster_m, "m Kantenlänge\n")
