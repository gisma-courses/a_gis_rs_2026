# WS06: feste Waldbezugsflächen, gemeinsames Datumspaar und gemeinsame Pixel.
library(terra)
fenster_m <- 250L
vergleich_dateien <- c(
  fenster = paste0("output/landschaftsregionen/", fenster_m, "m/fenster_ids.tif"),
  anteil = paste0("output/landschaftsregionen/", fenster_m, "m/anteil_ids.tif"),
  anteil_und_rand = paste0("output/landschaftsregionen/", fenster_m, "m/anteil_und_rand_ids.tif"),
  ndvi_alle = "output/ndvi_segmente/niveau_alle/k25_c01_ids.tif",
  ndvi_start = "output/ndvi_segmente/niveau_start/k25_c01_ids.tif"
)
if (!all(file.exists(vergleich_dateien))) stop("Zuerst block2_06_landschaftsregionen.R und block2_07_ndvi_regionen.R einschließlich Startvariante ausführen.")
ziel <- file.path("output/regionenvergleich", paste0(fenster_m, "m"))
dir.create(ziel, recursive = TRUE, showWarnings = FALSE)
landschaft <- dirname(vergleich_dateien[["fenster"]])
daten <- read.csv("output/ndvi_banddaten.csv")
datum <- c("2018-06-29", "2019-06-29")
band <- daten$band[match(datum, daten$datum)]
stopifnot(!anyNA(band))
ndvi <- rast("output/ndvi_reihe.tif")[[band]]
klassen <- rast(file.path(landschaft, "clc5.tif"))
stopifnot(compareGeom(ndvi[[1]], klassen))
vorlage <- ndvi[[1]]
auf_10m <- function(datei) {
  r <- rast(datei)
  if (compareGeom(r, vorlage, stopOnError = FALSE)) return(r)
  stopifnot(same.crs(r, vorlage))
  zellen <- cellFromXY(r, xyFromCell(vorlage, seq_len(ncell(vorlage))))
  setValues(vorlage, values(r, mat = FALSE)[zellen])
}
grenzen <- rast(lapply(vergleich_dateien, auf_10m))
names(grenzen) <- names(vergleich_dateien)

# Fenster verwenden alle Pixel des Datumspaars. Für den direkten Vergleich
# der Abgrenzungen zählt deren gemeinsame, an allen fünf Tagen gültige Fläche.
v <- values(ndvi)
clc <- values(klassen, mat = FALSE)
wald <- clc %in% 311:313
paar <- is.finite(v[, 1]) & is.finite(v[, 2])
g <- values(grenzen)
flaeche <- !is.na(g[, "fenster"])
gemeinsam <- flaeche & rowSums(is.na(g)) == 0 & paar
stopifnot(any(wald & gemeinsam))
hoehe <- rep(NA_real_, ncell(vorlage))
if (file.exists("data/hoehe_30m.tif")) {
  # Nur eine Kontextvariable. Die originale Rasterweite bleibt 30 m.
  hoehe <- values(project(rast("data/hoehe_30m.tif"), vorlage, method = "bilinear"), mat = FALSE)
  stopifnot(all(is.finite(hoehe[flaeche])))
}
diff <- v[, 2] - v[, 1]
delta <- setValues(vorlage, ifelse(wald & paar & flaeche, diff, NA))
writeRaster(delta, file.path(ziel, "delta_ndvi_wald_2019_2018.tif"), overwrite = TRUE)
writeRaster(setValues(vorlage, ifelse(wald & gemeinsam, 1, NA)),
            file.path(ziel, "gemeinsame_waldpixel.tif"), overwrite = TRUE)

mit_werten <- function(d, maske) {
  indices <- split(which(maske), d[maske])
  do.call(rbind, lapply(names(indices), function(id) {
    i <- indices[[id]]
    f <- i[wald[i]]
    p <- f[paar[f]]
    a <- table(factor(clc[f], levels = 311:313))
    data.frame(region_id = as.integer(id), n_pixel = length(i), n_wald = length(f),
               n_wald_paar = length(p), waldanteil = length(f) / length(i),
               laubanteil_wald = if (length(f)) a[1] / length(f) else NA_real_,
               nadelanteil_wald = if (length(f)) a[2] / length(f) else NA_real_,
               mischanteil_wald = if (length(f)) a[3] / length(f) else NA_real_,
               hauptwaldtyp = if (length(f) && sum(a == max(a)) == 1) names(a)[which.max(a)] else NA_character_,
               hoehe_wald_m = if (length(f) && all(is.finite(hoehe[f]))) mean(hoehe[f]) else NA_real_,
               ndvi_2018 = if (length(p)) mean(v[p, 1]) else NA_real_,
               ndvi_2019 = if (length(p)) mean(v[p, 2]) else NA_real_,
               delta_ndvi = if (length(p)) mean(diff[p]) else NA_real_,
               sd_delta_ndvi = if (length(p) > 1) sd(diff[p]) else NA_real_)
  }))
}
fenster <- mit_werten(g[, "fenster"], flaeche)
kennwerte <- read.csv(file.path(landschaft, "fenster_kennwerte.csv"))
fenster <- merge(fenster, kennwerte[c("fenster_id", "ed_m_ha")],
                 by.x = "region_id", by.y = "fenster_id")
names(fenster)[1] <- "fenster_id"
write.csv(fenster, file.path(ziel, "fenster_wald.csv"), row.names = FALSE)

# Ein Fensterpaar anhand der Landbedeckung auswählen, ohne die NDVI-Differenz
# zur Rangfolge zu verwenden. Die Fenster-IDs stehen auch in der Karte.
auswahl <- subset(fenster, n_wald_paar >= 30 & n_wald_paar >= 0.8*n_wald &
                   waldanteil >= 0.25 & !is.na(hauptwaldtyp))
bestes <- integer()
if (nrow(auswahl) >= 2) {
  paare <- combn(seq_len(nrow(auswahl)), 2)
  a <- auswahl[paare[1, ], ]
  b <- auswahl[paare[2, ], ]
  gap <- abs(a$ed_m_ha - b$ed_m_ha)
  ok <- which(abs(a$waldanteil - b$waldanteil) <= 0.10 &
              a$hauptwaldtyp == b$hauptwaldtyp & gap > 0)
  if (length(ok)) bestes <- paare[, ok[which.max(gap[ok])]]
}
write.csv(auswahl[bestes, ], file.path(ziel, "fensterpaar.csv"), row.names = FALSE)
fenster$im_fensterpaar <- fenster$fenster_id %in% auswahl$fenster_id[bestes]
fenster_karte <- merge(as.polygons(rast(vergleich_dateien[["fenster"]]), aggregate = FALSE),
                       fenster, by = "fenster_id")
writeVector(fenster_karte, file.path(ziel, "fenster_wald.gpkg"), overwrite = TRUE)

# Dieselbe gemeinsame Basis für alle vier Abgrenzungen.
resultate <- do.call(rbind, lapply(names(grenzen)[-1], function(name) {
  t <- mit_werten(g[, name], gemeinsam)
  t$abgrenzung <- name
  t
}))
stopifnot(all(tapply(resultate$n_wald_paar, resultate$abgrenzung, sum) == sum(wald & gemeinsam)))
write.csv(resultate, file.path(ziel, "regionen_wald.csv"), row.names = FALSE)
gueltig <- subset(resultate, n_wald_paar > 0)
ueberblick <- do.call(rbind, lapply(split(gueltig, gueltig$abgrenzung), function(t) {
  summe_quadrate <- sum((t$n_wald_paar - 1) * t$sd_delta_ndvi^2, na.rm = TRUE)
  data.frame(abgrenzung = t$abgrenzung[1], n_regionen_mit_wald = nrow(t),
             n_wald_paar = sum(t$n_wald_paar),
             mittleres_delta_ndvi = weighted.mean(t$delta_ndvi, t$n_wald_paar),
             sd_innerhalb_regionen = sqrt(summe_quadrate / sum(t$n_wald_paar)))
}))
write.csv(ueberblick, file.path(ziel, "abgrenzungen.csv"), row.names = FALSE)
print(auswahl[bestes, c("fenster_id", "waldanteil", "ed_m_ha", "hauptwaldtyp", "delta_ndvi")])

png(file.path(ziel, "abgrenzungen.png"), width = 1450, height = 1000)
par(mfrow = c(2, 2), mar = c(2, 2, 3, 5))
titel <- c("CLC5: Waldanteil", "CLC5: Waldanteil und Waldranddichte",
           "NDVI: fünf Termine", "NDVI: Ausgangsbild")
for (i in seq_along(titel)) {
  plot(delta, range = c(-0.2, 0.2), col = hcl.colors(40, "Blue-Red 3"),
       axes = FALSE, main = titel[i])
  ids <- rast(vergleich_dateien[i+1])
  plot(as.polygons(ids, aggregate = TRUE), add = TRUE, border = "grey25", lwd = 0.6)
}
dev.off()
