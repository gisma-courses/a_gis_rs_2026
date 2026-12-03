# Nachtrag zu WS04: Zusammensetzung, Anordnung und Fenstergröße vergleichen.
# Eingabe: data/landbedeckung.tif oder exdata/lc_small.tif aus dem Projekt 2024.
# Kategorisch, metrisch, mindestens 8 km breit/hoch.
# Ausgabe: output/muster/ mit Rastern, Kennwerten und Klassenanteilen.
library(terra)
library(landscapemetrics)

eingabe <- "data/landbedeckung.tif"
if (!file.exists(eingabe) && file.exists("exdata/lc_small.tif")) {
  eingabe <- "exdata/lc_small.tif"
}
x <- rast(eingabe)
stopifnot(nlyr(x) == 1, !is.lonlat(x))
v <- values(x, mat = FALSE)
stopifnot(any(is.finite(v)), all(is.na(v) | (is.finite(v) & v == round(v))))
if (min(xmax(x) - xmin(x), ymax(x) - ymin(x)) < 8000) {
  stop("Für die Fenstervergleiche mindestens 8 km Kantenlänge bereitstellen.")
}
z <- "output/muster"
dir.create(z, recursive = TRUE, showWarnings = FALSE)

# Nur gültige Zellwerte umordnen; NoData und Klassenhäufigkeiten bleiben erhalten.
set.seed(42)
y <- x
innen <- which(!is.na(v))
v[innen] <- v[innen][sample.int(length(innen))]
values(y) <- v
varianten <- list(original = x, umgeordnet = y)
mitte <- c((xmin(x) + xmax(x)) / 2, (ymin(x) + ymax(x)) / 2)
for (km in c(2, 4, 8)) {
  h <- km * 500
  varianten[[paste0("fenster_", km, "km")]] <- crop(
    x, ext(mitte[1] - h, mitte[1] + h, mitte[2] - h, mitte[2] + h), snap = "in")
}
# Die weiteren Originalbeispiele ergänzen, wenn das Projekt 2024 geöffnet ist.
for (name in c("r1", "r9", "lc_small2")) {
  datei <- file.path("exdata", paste0(name, ".tif"))
  if (file.exists(datei)) varianten[[name]] <- rast(datei)
}
kennwerte <- anteile <- list()
for (name in names(varianten)) {
  r <- varianten[[name]]
  f <- freq(r)
  f$anteil <- f$count / sum(f$count)
  f$variante <- name
  anteile[[name]] <- f
  kennwerte[[name]] <- data.frame(
    variante = name, n_pixel = sum(f$count),
    breite_m = xmax(r) - xmin(r), hoehe_m = ymax(r) - ymin(r),
    shdi = lsm_l_shdi(r)$value,
    # Zellbasierte Shannon-Entropie in Bits ist SHDI / log(2).
    h_zellen_bits = -sum(f$anteil * log2(f$anteil)),
    ai = lsm_l_ai(r, directions = 4)$value,
    # Außenrand nicht mitzählen. TE ist eine Länge, ED eine Länge je Fläche.
    te_m = lsm_l_te(r, count_boundary = FALSE)$value,
    ed_m_pro_ha = lsm_l_ed(r, count_boundary = FALSE)$value,
    # ENT verwendet Randhäufigkeiten aus Nachbarschaftspaaren.
    ent_bits = lsm_l_ent(r, neighbourhood = 4, base = "log2")$value,
    relmutinf = lsm_l_relmutinf(r, neighbourhood = 4, base = "log2")$value)
  # Kategorische Farbtabelle auch nach crop() im GeoTIFF erhalten.
  typ <- if (all(f$value >= 0 & f$value < 255)) "INT1U" else if (
    all(f$value >= 0 & f$value < 65535)) "INT2U" else "INT4S"
  if (typ != "INT1U") coltab(r) <- NULL
  writeRaster(r, file.path(z, paste0(name, ".tif")), datatype = typ, overwrite = TRUE)
}
kennwerte <- do.call(rbind, kennwerte)
write.csv(kennwerte, file.path(z, "kennwerte.csv"), row.names = FALSE)
write.csv(do.call(rbind, anteile), file.path(z, "klassenanteile.csv"), row.names = FALSE)
writeLines(capture.output(sessionInfo()), file.path(z, "sessionInfo.txt"))
print(kennwerte)
