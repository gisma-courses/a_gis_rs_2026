# Sitzung 8: unabhängig beschriftete Burgwald-Testreferenzen auswerten.
# Vorher output/burgwald/testpunkte_vorlage.gpkg in data/ kopieren, in QGIS
# als burgwald_referenzen.gpkg speichern und Type, Quelle und Datum eintragen.
# Trainingsvorschläge werden bei dieser Güteprüfung ausgeschlossen.
library(terra)
library(sf)
library(caret)
source("scripts/block3_wald_hilfsfunktionen.R")

datei <- "data/burgwald_referenzen.gpkg"
if (!file.exists(datei)) {
  stop("Unabhängige Burgwald-Referenzen fehlen. Die Testpunktvorlage nach data/ kopieren, ",
       "als burgwald_referenzen.gpkg speichern und anhand einer unabhängigen Quelle beschriften.")
}
meta <- readRDS("output/waldmodell/modellbezug.rds")
f <- st_read(datei, quiet = TRUE)
felder <- c("Type", "rolle", "referenzquelle", "referenzdatum")
if (!all(felder %in% names(f))) stop("Referenzattribute fehlen: ", paste(setdiff(felder, names(f)), collapse = ", "))
f <- st_make_valid(f)
test <- f[f$rolle %in% "test", ]
training <- f[f$rolle %in% "training", ]
if (!nrow(test)) stop("Keine Referenzen mit rolle = test vorhanden.")
for (feld in c("Type", "referenzquelle", "referenzdatum")) {
  if (anyNA(test[[feld]]) || any(!nzchar(trimws(as.character(test[[feld]]))))) {
    stop("Testreferenzen sind unvollständig: ", feld, ". Modellvorhersagen sind keine Referenzbeschriftung.")
  }
}
if (any(!test$Type %in% meta$klassen)) {
  stop("Unbekannte Referenzklassen: ", paste(setdiff(test$Type, meta$klassen), collapse = ", "))
}
test$referenzdatum <- as.Date(test$referenzdatum)
if (anyNA(test$referenzdatum)) stop("Referenzdatum im Format JJJJ-MM-TT eintragen.")
if (nrow(training) && any(lengths(st_intersects(test, training)) > 0)) {
  stop("Test- und Trainingsreferenzen überlappen. Ganze Referenzflächen getrennt halten.")
}
karte <- rast("output/burgwald/klassen.tif")
levels(karte) <- NULL  # Die gespeicherten Klassen-IDs unverändert auslesen.
test <- st_transform(test, crs(karte))
test$referenz_id <- seq_len(nrow(test))
raster <- c(karte, rast("output/burgwald/aoa.tif"),
             rast("output/burgwald/di.tif"), rast("output/burgwald/lpd.tif"))
names(raster) <- c("klasse_id", "AOA", "DI", "LPD")
d <- extract(raster, vect(test), cells = TRUE)
d <- d[is.finite(d$klasse_id), ]
if (!nrow(d)) stop("Keine gültigen Kartenpixel an den Testreferenzen.")
mehrfach <- duplicated(d$cell) | duplicated(d$cell, fromLast = TRUE)
if (any(mehrfach)) stop("Mehrere Testreferenzen beziehen sich auf dieselbe Rasterzelle.")
set.seed(84)
indices <- unlist(lapply(split(seq_len(nrow(d)), d$ID), function(i) {
  i[sample.int(length(i), min(5, length(i)))]
}), use.names = FALSE)
d <- d[indices, , drop = FALSE]
d$referenz <- test$Type[d$ID]
d$vorhersage <- meta$klassen[d$klasse_id]
d$referenzquelle <- test$referenzquelle[d$ID]
d$referenzdatum <- test$referenzdatum[d$ID]
z <- "output/burgwald/referenzpruefung"
dir.create(z, recursive = TRUE, showWarnings = FALSE)
write.csv(d, file.path(z, "testvorhersagen.csv"), row.names = FALSE)
for (bereich in c("gesamt", "innerhalb_aoa", "ausserhalb_aoa")) {
  a <- if (bereich == "gesamt") d else d[d$AOA == if (bereich == "innerhalb_aoa") 1 else 0, ]
  if (!nrow(a)) next
  guete <- wald_guete(a$vorhersage, a$referenz, meta$klassen)
  wald_guete_speichern(guete, file.path(z, bereich))
  cat("\nBurgwald-Güte:", bereich, "\n")
  print(guete$matrix); print(guete$klassen); print(guete$gesamt)
}
cat("Geprüfte Referenzobjekte:", length(unique(d$ID)), "; Kartenpixel:", nrow(d), "\n")
cat("Die Kennwerte gelten für die geprüfte Stichprobe. Erhebungszeitpunkt und Auswahl der Referenzen mitberichten.\n")
