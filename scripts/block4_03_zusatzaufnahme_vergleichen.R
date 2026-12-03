# WS10: zusätzlichen Sommertermin zunächst in einer Projektkopie abrufen.
# Originalauswahl und Originaldaten bleiben im Ausgangsprojekt erhalten.
library(terra)
library(sf)
datum_a <- as.Date("2018-06-29")
datum_b <- as.Date("2019-06-29")
datum_zusatz <- as.Date(NA_character_)  # Abgerufenen Termin hier eintragen.
zusatz_datei <- "data/sentinel_zusatz/s2_ZUSATZDATUM.tif"
if (is.na(datum_zusatz) || !file.exists(zusatz_datei)) {
  stop("Zusatztermin und Pfad zum abgerufenen 6-Band-TIFF eintragen; siehe WS10 und README.md.")
}
stopifnot(!datum_zusatz %in% c(datum_a, datum_b))
stopifnot(format(datum_zusatz, "%Y") %in% format(c(datum_a, datum_b), "%Y"))
dateien <- c(file.path("data/sentinel", paste0("s2_", c(datum_a, datum_b), ".tif")), zusatz_datei)
scl <- read.csv("data/qualitaetsmaske.csv")$scl
ndvi <- lapply(dateien, function(datei) {
  r <- rast(datei); stopifnot(nlyr(r) == 6)
  ifel(r[[6]] == 1 & r[[5]] %in% scl & (r[[3]] + r[[4]]) > 0,
       (r[[4]] - r[[3]]) / (r[[4]] + r[[3]]), NA)
})
stopifnot(compareGeom(ndvi[[1]], ndvi[[2]]), compareGeom(ndvi[[1]], ndvi[[3]]))
x <- rast(ndvi); gemeinsam <- sum(!is.na(x)) == 3
x <- mask(x, gemeinsam, maskvalues = 0)
names(x) <- c("ausgang", "vergleich", "zusatz")
f <- st_read("data/vergleichsflaechen.gpkg", quiet = TRUE) |> st_transform(crs(x))
mittel <- extract(x, vect(f), fun = mean, na.rm = TRUE)
anzahl <- extract(ifel(gemeinsam, 1, NA), vect(f), fun = sum, na.rm = TRUE)[, 2]
tab <- data.frame(typ = f$typ, n_gemeinsam = anzahl, mittel[, -1],
                   datum_a = datum_a, datum_b = datum_b, datum_zusatz = datum_zusatz)
tab$delta_original <- tab$vergleich - tab$ausgang
tab$delta_zusatz <- if (format(datum_zusatz, "%Y") == format(datum_a, "%Y"))
  tab$vergleich - tab$zusatz else tab$zusatz - tab$ausgang
dir.create("output/zusatztermin", recursive = TRUE, showWarnings = FALSE)
write.csv(tab, "output/zusatztermin/flaechenvergleich.csv", row.names = FALSE)
writeRaster(x, "output/zusatztermin/ndvi_gemeinsam.tif", overwrite = TRUE)
writeRaster(gemeinsam, "output/zusatztermin/gemeinsame_pixel.tif", overwrite = TRUE)
