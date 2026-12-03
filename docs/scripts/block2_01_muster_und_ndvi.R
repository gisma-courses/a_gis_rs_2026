# Kategoriale und kontinuierliche Muster im 10 x 10 km großen Burgwald-Kontext.
# Methoden nach Jakub Nowosad, EON Summer School 2024:
# https://jakubnowosad.com/eon2024/
# Kategorial: SHDI/AI sowie H/U aus Vierer-Nachbarschaften.
# Kontinuierlich: NDVI-Wertevektoren, PCA und euklidische Ähnlichkeit.
# Im entpackten Projekt burgwald_muster_10km.Rproj ausführen.
library(terra)
library(landscapemetrics)

# 1. Eingaben und Einstellungen ----------------------------------------
datenordner <- "data/muster_10km"
ausgabe <- "output/muster_10km"
dir.create(ausgabe, recursive = TRUE, showWarnings = FALSE)
set.seed(42)
beispiele <- sort(sample.int(100, 6))
referenz_id <- beispiele[1]
termine <- as.Date(c("2018-06-29", "2019-06-29", "2020-08-07", "2021-06-13", "2022-08-12"))
vorlage <- rast(nrows = 1000, ncols = 1000, xmin = 481000, xmax = 491000,
                ymin = 5639000, ymax = 5649000, crs = "EPSG:32632")
legende <- read.csv(file.path(datenordner, "clc_legende.csv"), stringsAsFactors = FALSE)
roh <- rast(file.path(datenordner, "corine_2018_100m.tif"))
klassen <- classify(roh, cbind(legende$rasterwert, legende$code), others = NA)
stopifnot(nrow(klassen) == 100, ncol(klassen) == 100, all(res(klassen) == 100),
          identical(as.vector(ext(klassen)), as.vector(ext(vorlage))))
if (anyNA(values(klassen))) stop("CORINE deckt den 10-km-Ausschnitt nicht vollständig ab.")
stopifnot(all(unique(values(klassen, mat = FALSE)) %in% legende$code))
writeRaster(klassen, file.path(ausgabe, "corine_100m.tif"), datatype = "INT2U", overwrite = TRUE)

# 2. Sentinel-Indizes auf dem gemeinsamen Gitter ------------------------
metadaten <- jsonlite::fromJSON(file.path(datenordner, "stac_auswahl.json"), simplifyVector = FALSE)
ndvi_liste <- lapply(as.character(termine), function(tag) {
  item <- Filter(function(i) substr(i$properties$datetime, 1, 10) == tag, metadaten$features)[[1]]
  lese_reflexion <- function(key) {
    r <- rast(file.path(datenordner, "sentinel", paste0(tag, "_", key, ".tif")))
    stopifnot(compareGeom(r, vorlage))
    # Rohwerte genau einmal anhand der STAC-Metadaten umrechnen.
    scoff(r) <- matrix(c(1, 0), nrow = 1)
    info <- item$assets[[key]][["raster:bands"]][[1]]
    r <- ifel(r == info$nodata, NA, r)
    angewandt <- item$properties[["earthsearch:boa_offset_applied"]]
    stopifnot(is.logical(angewandt), length(angewandt) == 1, !is.na(angewandt))
    offset <- if (angewandt) 0 else info$offset
    r * info$scale + offset
  }
  rot <- lese_reflexion("red")
  nir <- lese_reflexion("nir")
  scl <- rast(file.path(datenordner, "sentinel", paste0(tag, "_scl.tif")))
  scl <- resample(scl, vorlage, method = "near")
  gueltig <- scl %in% c(4, 5, 6, 7) & (rot + nir) > 0
  ndvi <- ifel(gueltig, (nir - rot) / (nir + rot), NA)
  names(ndvi) <- paste0("NDVI_", gsub("-", "", tag))
  writeRaster(ndvi, file.path(ausgabe, paste0(names(ndvi), ".tif")), overwrite = TRUE)
  ndvi
})
ndvi <- rast(ndvi_liste)
# Alle fünf Komponenten der Szenenvektoren stammen aus derselben Zellmenge.
gemeinsam <- sum(!is.na(ndvi)) == length(termine)
ndvi <- mask(ndvi, gemeinsam, maskvalues = 0)
writeRaster(gemeinsam, file.path(ausgabe, "gemeinsame_pixel.tif"), overwrite = TRUE)
write.csv(data.frame(band = seq_along(termine), datum = termine),
          file.path(ausgabe, "banddaten.csv"), row.names = FALSE)

# 3. Ein gemeinsames 1-km-Szenengitter für beide Datentypen --------------
szenen <- rast(nrows = 10, ncols = 10, extent = ext(vorlage), crs = crs(vorlage))
values(szenen) <- seq_len(ncell(szenen))
names(szenen) <- "szene_id"
grenzen <- function(k) {
  xy <- xyFromCell(szenen, k)
  ext(xy[1] - 500, xy[1] + 500, xy[2] - 500, xy[2] + 500)
}
writeRaster(szenen, file.path(ausgabe, "szenen_ids.tif"), datatype = "INT1U", overwrite = TRUE)
# Für Pixelwerte die Szenen-ID direkt aus der Lage bestimmen.
id <- cellFromXY(szenen, xyFromCell(vorlage, seq_len(ncell(vorlage))))
v <- values(ndvi)
kennwerte <- lapply(seq_len(ncell(szenen)), function(k) {
  teil <- crop(klassen, grenzen(k))
  i <- which(id == k)
  gueltig <- rowSums(is.finite(v[i, , drop = FALSE])) == length(termine)
  h <- lsm_l_ent(teil, neighbourhood = 4, base = "log2")$value
  u <- if (h < 1e-12) NA_real_ else lsm_l_relmutinf(
    teil, neighbourhood = 4, ordered = TRUE, base = "log2")$value
  d <- data.frame(szene_id = k, n_clc = ncell(teil), n_sentinel = length(i), n_gemeinsam = sum(gueltig),
                  anteil_gueltig = mean(gueltig),
                  waldanteil = mean(values(teil, mat = FALSE) %in% 311:313),
                  shdi = lsm_l_shdi(teil)$value,
                  ai = lsm_l_ai(teil, directions = 4)$value,
                  ent_bits = h, relmutinf = u)
  mittel <- if (any(gueltig)) colMeans(v[i[gueltig], , drop = FALSE]) else rep(NA_real_, length(termine))
  d[names(ndvi)] <- as.list(mittel)
  d
})
tabelle <- do.call(rbind, kennwerte)
write.csv(tabelle, file.path(ausgabe, "szenen_kennwerte.csv"), row.names = FALSE)
clc_id <- cellFromXY(szenen, xyFromCell(klassen, seq_len(ncell(klassen))))
anteile <- as.data.frame(table(szene_id = factor(clc_id, levels = 1:100),
                              klasse = factor(values(klassen, mat = FALSE), levels = legende$code)))
anteile$anteil <- anteile$Freq / 100
write.csv(anteile, file.path(ausgabe, "szenen_klassenanteile.csv"), row.names = FALSE)

# 4. Fünf kontinuierliche Szenenwerte im Merkmalsraum vergleichen --------
# Ein Szenenmittel fasst jeweils dieselben gültigen Pixel zusammen.
# 90 % gemeinsame Abdeckung als dokumentierte Auswahlentscheidung.
verwendet <- tabelle$anteil_gueltig >= 0.90 & complete.cases(tabelle[names(ndvi)])
if (sum(verwendet) < 6) stop("Zu wenige Szenen mit mindestens 90 % gemeinsamer Abdeckung.")
if (!verwendet[referenz_id]) stop("Die Referenzszene hat zu wenige gemeinsame Pixel.")
profile <- as.matrix(tabelle[verwendet, names(ndvi)])
# Alle Komponenten sind NDVI. Zentrieren, aber nicht pro Datum standardisieren.
pca <- prcomp(profile, center = TRUE, scale. = FALSE)
erklaert <- 100 * pca$sdev^2 / sum(pca$sdev^2)
projektion <- data.frame(szene_id = tabelle$szene_id[verwendet], pca$x[, 1:2])
write.csv(projektion, file.path(ausgabe, "pca_szenen.csv"), row.names = FALSE)
write.csv(data.frame(datum = termine, pca$rotation), file.path(ausgabe, "pca_ladungen.csv"), row.names = FALSE)
write.csv(data.frame(komponente = seq_along(erklaert), varianz_prozent = erklaert),
          file.path(ausgabe, "pca_varianz.csv"), row.names = FALSE)
referenz <- as.numeric(tabelle[tabelle$szene_id == referenz_id, names(ndvi)])
# Euklidische Suche wie in Nowosads spquery-Beispiel, hier in Basis-R.
distanz <- sqrt(rowSums(sweep(profile, 2, referenz)^2))
suche <- data.frame(szene_id = tabelle$szene_id[verwendet], distanz = distanz)
suche <- suche[order(suche$distanz, suche$szene_id), ]
write.csv(suche, file.path(ausgabe, "aehnlichkeit.csv"), row.names = FALSE)
write.csv(tabelle[tabelle$szene_id %in% beispiele, ], file.path(ausgabe, "beispielszenen.csv"), row.names = FALSE)

# 5. Karten und XY-Plots mit durchgängigen Szenen-IDs -------------------
label_position <- setNames(c(3, 2, 4, 2, 2, 3), beispiele)
beispiel_farbe <- setNames(c("#004488", "#DDAA33", "#BB5566", "#228833", "#AA3377", "#33BBEE"), beispiele)
zeichne_klassen <- function(r, ...) {
  k <- classify(r, cbind(legende$code, seq_len(nrow(legende))), others = NA)
  plot(k, col = legende$farbe, breaks = seq(0.5, nrow(legende) + 0.5), legend = FALSE, axes = FALSE, ...)
}
markiere <- function(x, y, ids, farben = beispiel_farbe) {
  for (k in beispiele) {
    i <- which(ids == k)
    if (length(i) && is.finite(x[i]) && is.finite(y[i])) {
      points(x[i], y[i], pch = 21, bg = farben[as.character(k)], col = "white", cex = 1.5)
      text(x[i], y[i], labels = k, pos = label_position[as.character(k)], cex = 0.8)
    }
  }
}
# Für Labels die Rasterzellmittelpunkte verwenden.
mitte <- xyFromCell(szenen, seq_len(ncell(szenen)))

png(file.path(ausgabe, "gebiet.png"), width = 1800, height = 1200, res = 150)
layout(matrix(c(1, 2, 3, 3), nrow = 2, byrow = TRUE), heights = c(1, 0.18))
par(mar = c(1, 1, 3, 1))
zeichne_klassen(klassen, main = "CORINE 2018 · 100-m-Raster")
abline(v = seq(481000, 491000, 1000), h = seq(5639000, 5649000, 1000),
       col = adjustcolor("black", 0.25), lwd = 0.4)
for (k in beispiele) text(mitte[k, 1], mitte[k, 2], k, font = 2, cex = 0.9)
rgb <- rast(lapply(c("red", "green", "blue"), function(key) {
  r <- rast(file.path(datenordner, "sentinel", paste0("2018-06-29_", key, ".tif")))
  scoff(r) <- matrix(c(1, 0), nrow = 1)
  clamp(r, lower = 0, upper = 3000)
}))
plotRGB(rgb, r = 1, g = 2, b = 3, scale = 3000, stretch = NULL, mar = c(1, 1, 3, 1), axes = FALSE,
        main = "Sentinel-2 · 29.06.2018")
abline(v = seq(481000, 491000, 1000), h = seq(5639000, 5649000, 1000),
       col = adjustcolor("white", 0.5), lwd = 0.4)
for (k in beispiele) text(mitte[k, 1], mitte[k, 2], k, col = "white", font = 2, cex = 0.9)
par(mar = c(0, 1, 0, 1))
plot.new()
legend("center", legend = paste(legende$code, legende$bezeichnung), fill = legende$farbe,
       bty = "n", cex = 0.75, ncol = 3)
dev.off()

png(file.path(ausgabe, "szenen_corine.png"), width = 1800, height = 1100, res = 150)
par(mfrow = c(2, 3), mar = c(1, 1, 2, 1))
for (k in beispiele) zeichne_klassen(crop(klassen, grenzen(k)), main = paste("Szene", k, "· 1 km²"))
dev.off()

png(file.path(ausgabe, "kategorien_xy.png"), width = 1800, height = 850, res = 150)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2, 1))
plot(tabelle$shdi, tabelle$ai, pch = 16, col = "grey65", xlab = "SHDI", ylab = "AI (%)")
markiere(tabelle$shdi, tabelle$ai, tabelle$szene_id)
plot(tabelle$ent_bits, tabelle$relmutinf, pch = 16, col = "grey65",
     xlab = "Marginale Entropie H (Bits)", ylab = "Relative gegenseitige Information U", ylim = c(0, 1))
markiere(tabelle$ent_bits, tabelle$relmutinf, tabelle$szene_id)
dev.off()

png(file.path(ausgabe, "sentinel_xy.png"), width = 1800, height = 850, res = 150)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2.5, 1))
x <- tabelle[verwendet, names(ndvi)[1]]
y <- tabelle[verwendet, names(ndvi)[2]]
lims <- range(c(x, y), finite = TRUE)
plot(x, y, pch = 16, col = "grey65", xlim = lims, ylim = lims,
     xlab = "Szenenmittel NDVI · 29.06.2018", ylab = "Szenenmittel NDVI · 29.06.2019")
abline(0, 1, lty = 2, col = "grey50")
markiere(x, y, tabelle$szene_id[verwendet])
plot(projektion$PC1, projektion$PC2, pch = 16, col = "grey65",
     xlab = sprintf("PC1 (%.1f %% Varianz)", erklaert[1]),
     ylab = sprintf("PC2 (%.1f %% Varianz)", erklaert[2]))
markiere(projektion$PC1, projektion$PC2, projektion$szene_id)
dev.off()

png(file.path(ausgabe, "sentinel_profile.png"), width = 1500, height = 850, res = 150)
par(mar = c(4.5, 4.5, 2, 1))
plot(range(termine), c(0, 1), type = "n", xlab = "Aufnahmedatum", ylab = "Mittlerer NDVI auf gemeinsamen Pixeln")
for (k in beispiele) lines(termine, as.numeric(tabelle[k, names(ndvi)]), type = "b", pch = 16,
                           col = beispiel_farbe[as.character(k)], lwd = 1.5)
legend("bottomleft", paste("Szene", beispiele), col = beispiel_farbe, lty = 1, pch = 16, bty = "n", ncol = 3)
dev.off()

png(file.path(ausgabe, "sentinel_suche.png"), width = 1050, height = 1000, res = 150)
par(mar = c(2, 2, 3, 5))
karte <- setValues(szenen, NA_real_)
values(karte)[tabelle$szene_id[verwendet]] <- distanz
plot(karte, axes = FALSE, col = hcl.colors(30, "YlOrRd", rev = TRUE),
     main = paste("Euklidische Distanz zum NDVI-Vektor der Szene", referenz_id))
for (k in beispiele) text(mitte[k, 1], mitte[k, 2], k, font = 2, cex = 0.8)
dev.off()

writeLines(capture.output(sessionInfo()), file.path(ausgabe, "sessionInfo.txt"))
cat(sum(verwendet), "von 100 Szenen für den kontinuierlichen Vergleich verwendet.\n")
print(tabelle[tabelle$szene_id %in% beispiele, ])
print(head(suche, 6))
print(round(erklaert[1:2], 2))
