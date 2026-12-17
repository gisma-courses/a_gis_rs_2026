# Sitzung 8: gespeichertes Universitätswald-Modell auf den Burgwald anwenden.
library(terra)
library(sf)
library(caret)
library(CAST)
source("scripts/block3_wald_hilfsfunktionen.R")

z <- "output/burgwald"
dir.create(z, recursive = TRUE, showWarnings = FALSE)
modell <- readRDS("output/waldmodell/modell.rds")
modellbezug <- readRDS("output/waldmodell/modellbezug.rds")
bezug <- read.csv("data/waldaufnahmen.csv")
stopifnot(identical(modellbezug$variablen, wald_variablen),
          identical(modellbezug$bezug, bezug))
x <- wald_eingabe("burgwald")
punkte <- st_read("output/waldmodell/stichprobenpunkte.gpkg", quiet = TRUE)
stopifnot(nrow(punkte) == nrow(modell$trainingData))
klassen <- modellbezug$klassen
karte <- wald_karte(x, modell, klassen, file.path(z, "klassen.tif"))

# Der Grenzwert wird aus dem Training und seinen polygonweisen Faltungen bestimmt.
# Im Burgwald werden weder Skalierung noch Gewichtung oder Grenzwert neu angepasst.
td <- CAST::trainDI(modell, LPD = TRUE, verbose = FALSE, algorithm = "kd_tree")
saveRDS(td, file.path(z, "trainDI.rds"))
message("Burgwald: DI, AOA und LPD auf dem 10-m-Gitter berechnen ...")
a <- CAST::aoa(x, model = modell, trainDI = td, LPD = FALSE,
                verbose = FALSE, algorithm = "kd_tree")
a$LPD <- wald_lpd(x, td)
# Gegen den direkten CAST-Aufruf prüfen; beide zählen dieselben Trainingspunkte.
probezellen <- which(rowSums(is.finite(values(x))) == nlyr(x))
probezellen <- probezellen[unique(round(seq(1, length(probezellen), length.out = 30)))]
direkt <- CAST::aoa(as.data.frame(values(x)[probezellen, , drop = FALSE]),
                     model = modell, trainDI = td, LPD = TRUE,
                     verbose = FALSE, algorithm = "kd_tree")
stopifnot(identical(as.numeric(direkt$LPD), as.numeric(values(a$LPD)[probezellen])))
writeRaster(a$DI, file.path(z, "di.tif"), overwrite = TRUE)
writeRaster(a$AOA, file.path(z, "aoa.tif"), datatype = "INT1U", overwrite = TRUE)
writeRaster(a$LPD, file.path(z, "lpd.tif"), overwrite = TRUE)
voll <- sum(!is.na(x)) == nlyr(x)
writeRaster(voll, file.path(z, "gueltige_pixel.tif"), overwrite = TRUE)
entfernung <- mask(distance(x[[1]], vect(punkte)), x[[1]])
writeRaster(entfernung, file.path(z, "entfernung_training_m.tif"), overwrite = TRUE)
aoa <- values(a$AOA, mat = FALSE)
di <- values(a$DI, mat = FALSE)
lpd <- values(a$LPD, mat = FALSE)
valid <- values(voll, mat = FALSE) == 1
inside <- valid & !is.na(aoa) & aoa == 1
inside[is.na(inside)] <- FALSE
write.csv(data.frame(datum = bezug$datum[bezug$gebiet == "burgwald"],
                      gueltige_pixel = sum(valid), innen_aoa = sum(inside),
                      anteil_aoa = sum(inside) / sum(valid), di_grenzwert = td$threshold,
                      lpd_median = median(lpd[valid], na.rm = TRUE)),
          file.path(z, "anwendungsbereich.csv"), row.names = FALSE)

# Geografische Übertragungsdistanz mit den Distanzen der Modellprüfung vergleichen.
cv_distanzen <- function(m) {
  unlist(lapply(seq_along(m$control$indexOut), function(i) {
    test <- m$control$indexOut[[i]]; train <- m$control$index[[i]]
    apply(as.matrix(st_distance(punkte[test, ], punkte[train, ])), 1, min)
  }), use.names = FALSE)
}
distanz <- list(punkt_cv = cv_distanzen(readRDS("output/waldmodell/punkte/modell.rds")),
                 polygon_cv = cv_distanzen(modell),
                 burgwald = values(entfernung, mat = FALSE)[valid])
distanz_tabelle <- do.call(rbind, lapply(names(distanz), function(n) {
  v <- distanz[[n]]
  data.frame(pruefung = n, minimum_m = min(v, na.rm = TRUE),
             median_m = median(v, na.rm = TRUE), maximum_m = max(v, na.rm = TRUE))
}))
write.csv(distanz_tabelle, file.path(z, "entfernungsvergleich.csv"), row.names = FALSE)
gd <- CAST::geodist(punkte, modeldomain = x, CVtest = modell$control$indexOut,
                    CVtrain = modell$control$index, samplesize = 1000)
saveRDS(gd, file.path(z, "geodist.rds"))
png(file.path(z, "geodist.png"), width = 1300, height = 900)
print(plot(gd)); dev.off()

# Beispiele für die Diskussion auswählen. Niedrig/hoch bezeichnet Quartile
# der LPD innerhalb der AOA, keinen allgemeinen Grenzwert für Kartengenauigkeit.
faelle <- list()
gebiet <- project(vect("data/aoi_burgwald.gpkg"), crs(x))
kern <- rasterize(buffer(gebiet, -75), x[[1]], field = 1, background = NA)
im_kern <- !is.na(values(kern, mat = FALSE))
zentral <- function(i) {
  if (any(im_kern[i])) i <- i[im_kern[i]]
  xy <- xyFromCell(x, i)
  mitte <- c((xmin(x) + xmax(x)) / 2, (ymin(x) + ymax(x)) / 2)
  i[which.min(rowSums(sweep(xy, 2, mitte)^2))]
}
if (any(inside)) {
  q <- quantile(lpd[inside], c(0.25, 0.75), na.rm = TRUE)
  faelle$innen_wenig_training <- zentral(which(inside & lpd <= q[1]))
  faelle$innen_viel_training <- zentral(which(inside & lpd >= q[2]))
}
outside <- which(valid & !is.na(aoa) & aoa == 0)
if (any(im_kern[outside])) outside <- outside[im_kern[outside]]
if (length(outside)) faelle$ausserhalb_aoa <- outside[which.max(di[outside])]
if (length(faelle)) {
  cells <- as.integer(unlist(faelle))
  xy <- xyFromCell(x, cells)
  eingaben <- values(x, mat = TRUE)[cells, , drop = FALSE]
  train <- scale(td$train[, td$variables, drop = FALSE],
                  center = td$scaleparam$`scaled:center`, scale = td$scaleparam$`scaled:scale`)
  neu <- scale(eingaben[, td$variables, drop = FALSE],
                center = td$scaleparam$`scaled:center`, scale = td$scaleparam$`scaled:scale`)
  for (j in seq_len(ncol(train))) {
    train[, j] <- train[, j] * unlist(td$weight[j])
    neu[, j] <- neu[, j] * unlist(td$weight[j])
  }
  naechste <- vapply(seq_len(nrow(neu)), function(i) {
    which.min(rowSums(sweep(train, 2, neu[i, ])^2))
  }, integer(1))
  class_id <- values(karte, mat = FALSE)[cells]
  tab <- data.frame(fall = names(faelle), x = xy[, 1], y = xy[, 2],
                     modellklasse = klassen[class_id], di = di[cells],
                     aoa = aoa[cells], lpd = lpd[cells],
                     naechster_trainingspunkt = naechste,
                     naechste_referenzklasse = as.character(punkte$Type[naechste]),
                     naechstes_referenzpolygon = punkte$poly_id[naechste])
  write.csv(tab, file.path(z, "diskussionsflaechen.csv"), row.names = FALSE)
  geometrien <- st_sfc(lapply(seq_len(nrow(xy)), function(i) {
    e <- ext(xy[i, 1] - 50, xy[i, 1] + 50, xy[i, 2] - 50, xy[i, 2] + 50)
    st_geometry(st_as_sf(as.polygons(e, crs = crs(x))))[[1]]
  }), crs = st_crs(crs(x)))
  vorschlaege <- st_sf(tab, Type = NA_character_, rolle = "training",
                       referenzquelle = NA_character_, referenzdatum = NA_character_,
                       geometry = geometrien)
  vorschlag_datei <- file.path(z, "nachdigitalisieren_vorlage.gpkg")
  if (!file.exists(vorschlag_datei)) st_write(vorschlaege, vorschlag_datei, quiet = TRUE)
  png(file.path(z, "burgwald_rgb_diskussion.png"), width = 1300, height = 1100)
  plotRGB(clamp(x[[c("B04", "B03", "B02")]], 0, 0.3), scale = 0.3)
  plot(st_geometry(vorschlaege), add = TRUE, border = "yellow", lwd = 2)
  text(xy[, 1], xy[, 2], seq_len(nrow(tab)), col = "yellow", pos = 3, font = 2)
  dev.off()
}

# Getrennte, zufällig ausgewählte Testpunkte: Modellklassen bleiben hier leer.
pruefdatei <- file.path(z, "testpunkte_vorlage.gpkg")
if (!file.exists(pruefdatei)) {
  set.seed(84)
  cells <- which(valid)
  cells <- cells[sample.int(length(cells), min(60, length(cells)))]
  xy <- xyFromCell(x, cells)
  tests <- st_as_sf(data.frame(referenz_id = seq_along(cells), x = xy[, 1], y = xy[, 2],
                               Type = NA_character_, rolle = "test",
                               referenzquelle = NA_character_, referenzdatum = NA_character_),
                     coords = c("x", "y"), crs = crs(x))
  st_write(tests, pruefdatei, quiet = TRUE)
}

png(file.path(z, "burgwald_klassen.png"), width = 1500, height = 1000)
plot(karte, col = hcl.colors(length(klassen), "Dark 3"), main = "Burgwald · Universitätswald-Modell")
dev.off()
png(file.path(z, "burgwald_aoa_di_lpd.png"), width = 1800, height = 650)
par(mfrow = c(1, 3))
plot(a$DI, main = "DI · Unterschied zum Training")
plot(a$AOA, main = "AOA · 1 innen / 0 außen")
plot(a$LPD, main = "LPD · ähnliche Trainingspunkte")
dev.off()
if (file.exists("data/vergleichsflaechen.gpkg")) {
  f <- st_read("data/vergleichsflaechen.gpkg", quiet = TRUE) |> st_transform(crs(x))
  werte <- extract(c(a$DI, a$AOA, a$LPD), vect(f), fun = mean, na.rm = TRUE)
  write.csv(data.frame(typ = f$typ, werte[, -1, drop = FALSE]),
            file.path(z, "vergleichsflaechen_block1.csv"), row.names = FALSE)
}
print(read.csv(file.path(z, "anwendungsbereich.csv")))
print(distanz_tabelle)
cat("Die Universitätswald-Güte ist keine gemessene Burgwald-Genauigkeit.\n")
cat("Für eine Burgwald-Fehlermatrix unabhängige Referenzen erfassen und Skript 03 ausführen.\n")
