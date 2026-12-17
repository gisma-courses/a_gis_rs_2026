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

# Zusammensetzung der vorhergesagten Karte; keine gemessenen Baumartenanteile.
klassen_id <- values(karte, mat = FALSE)
klassenverteilung <- do.call(rbind, lapply(seq_along(klassen), function(i) {
  j <- which(klassen_id == i)
  data.frame(klasse = klassen[i], pixel = length(j),
             anteil_prozent = 100 * length(j) / sum(valid),
             flaeche_ha = length(j) * prod(res(x)) / 10000,
             aoa_prozent = if (length(j)) 100 * mean(aoa[j] == 1) else NA_real_,
             ausserhalb_aoa = sum(aoa[j] == 0),
             di_median = if (length(j)) median(di[j]) else NA_real_,
             lpd_median = if (length(j)) median(lpd[j]) else NA_real_)
}))
write.csv(klassenverteilung, file.path(z, "klassenverteilung.csv"), row.names = FALSE)

# Alle Klassen gemeinsam dokumentieren: Quellgebietsfehler sind keine Zielgebietsgüte.
quellguete <- read.csv("output/waldmodell/polygone/klassenguete.csv")
names(quellguete)[-1] <- paste0("uniwald_", names(quellguete)[-1])
referenzen <- read.csv("output/waldmodell/stichprobe.csv")[, c("klasse", "polygone")]
names(referenzen)[2] <- "uniwald_referenzpolygone"
klassenpruefung <- merge(merge(klassenverteilung, quellguete, by = "klasse"),
                         referenzen, by = "klasse")
stopifnot(nrow(klassenpruefung) == length(klassen), setequal(klassenpruefung$klasse, klassen))
write.csv(klassenpruefung, file.path(z, "klassenpruefung_transfer.csv"), row.names = FALSE)

# Ein Beispiel je Ausgabeklasse: Welche Referenzklassen bilden dessen globale LPD?
# Die ausgewählten Einzelpixel sind keine repräsentative Güteprüfung der Klasse.
training_skaliert <- scale(as.matrix(td$train[, td$variables, drop = FALSE]),
                           center = td$scaleparam$`scaled:center`,
                           scale = td$scaleparam$`scaled:scale`)
gewichte <- vapply(seq_len(ncol(training_skaliert)), function(j) as.numeric(unlist(td$weight[j])), numeric(1))
training_skaliert <- sweep(training_skaliert, 2, gewichte, "*")
nachbarbeispiele <- list()
for (i in seq_along(klassen)) {
  ids <- which(klassen_id == i)
  if (!length(ids)) next
  zelle <- ids[which.min(abs(lpd[ids] - median(lpd[ids])))]
  neu <- scale(values(x)[zelle, td$variables, drop = FALSE],
                center = td$scaleparam$`scaled:center`, scale = td$scaleparam$`scaled:scale`)
  neu <- sweep(neu, 2, gewichte, "*")
  abstand <- sqrt(rowSums(sweep(training_skaliert, 2, neu[1, ])^2)) / td$trainDist_avrgmean
  nachbarn <- which(abstand < td$threshold)
  stopifnot(length(nachbarn) == lpd[zelle])
  xy <- xyFromCell(x, zelle)
  nachbarbeispiele[[i]] <- do.call(rbind, lapply(klassen, function(k) {
    j <- nachbarn[as.character(punkte$Type[nachbarn]) == k]
    data.frame(modellklasse = klassen[i], rasterzelle = zelle, x = xy[1], y = xy[2],
               globale_lpd = length(nachbarn), referenzklasse = k,
               aehnliche_punkte = length(j), referenzpolygone = length(unique(punkte$poly_id[j])))
  }))
}
write.csv(do.call(rbind, nachbarbeispiele), file.path(z, "trainingsnachbarn_beispiele.csv"), row.names = FALSE)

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
png(file.path(z, "geodist.png"), width = 1700, height = 1050, res = 170)
par(mar = c(5.5, 5, 4, 1.5), las = 1)
grenzen <- range(unlist(distanz), finite = TRUE)
stopifnot(grenzen[1] > 0)
x_grenzen <- c(grenzen[1] / 1.3, max(grenzen[2] * 1.15, 21000))
plot(NA, xlim = x_grenzen, ylim = c(0, 100),
     log = "x", xaxt = "n", xaxs = "i", yaxs = "i",
     xlab = "Entfernung zum nächsten Trainingspunkt (logarithmische Achse)",
     ylab = "Kumulierter Anteil (%)",
     main = "Test im Universitätswald und Anwendung im Burgwald")
ticks <- c(10, 30, 100, 300, 1000, 3000, 10000, 20000)
axis(1, at = ticks, labels = c("10 m", "30 m", "100 m", "300 m", "1 km", "3 km", "10 km", "20 km"))
abline(h = seq(0, 100, 25), col = "grey90")
abline(v = ticks, col = "grey93")
farben <- c("#0077BB", "#EE7733", "#009988")
for (i in seq_along(distanz)) {
  v <- distanz[[i]]
  v <- v[is.finite(v)]
  abstaende <- sort(unique(v))
  lines(c(x_grenzen[1], abstaende, x_grenzen[2]),
        c(0, 100 * ecdf(v)(abstaende), 100), type = "s", col = farben[i], lwd = 2.5)
  segments(median(v), 0, median(v), 50, col = farben[i], lty = 3)
}
legend("center", bty = "n", lwd = 2.5, col = farben,
       legend = c(paste0("Punkt-CV · Median ", round(median(distanz$punkt_cv)), " m"),
                  paste0("Polygon-CV · Median ", round(median(distanz$polygon_cv)), " m"),
                  paste0("Burgwald · Median ", format(round(median(distanz$burgwald) / 1000, 1), decimal.mark = ","), " km")))
dev.off()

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
  extrakt <- as.data.frame(extract(karte, vect(f), raw = TRUE))
  flaechenklassen <- do.call(rbind, lapply(seq_len(nrow(f)), function(i) {
    n <- tabulate(extrakt[extrakt$ID == i, 2], nbins = length(klassen))
    data.frame(typ = f$typ[i], klasse = klassen, pixel = n,
               anteil_prozent = if (sum(n)) 100 * n / sum(n) else NA_real_)
  }))
  write.csv(flaechenklassen, file.path(z, "vergleichsflaechen_klassen.csv"), row.names = FALSE)
}
print(read.csv(file.path(z, "anwendungsbereich.csv")))
print(distanz_tabelle)
cat("Die Universitätswald-Güte ist keine gemessene Burgwald-Genauigkeit.\n")
cat("Für eine Burgwald-Fehlermatrix unabhängige Referenzen erfassen und Skript 03 ausführen.\n")
