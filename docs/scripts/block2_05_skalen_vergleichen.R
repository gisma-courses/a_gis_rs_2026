# Fenstergröße variieren, Zellgröße und gemeinsame Mittelpunkte beibehalten.
# Signaturen und Mustersuche nach Nowosad. Eingaben aus block2_01_muster_und_ndvi.R.
library(terra)
library(comat)
source("scripts/block2_hilfsfunktionen.R")
ausgabe <- "output/muster_10km"
clc <- rast(file.path(ausgabe, "corine_100m.tif"))
szenen <- rast(file.path(ausgabe, "szenen_ids.tif"))
legende <- read.csv("data/muster_10km/clc_legende.csv", stringsAsFactors = FALSE)
codes <- sort(legende$code)
mitte <- xyFromCell(szenen, 1:100)
breiten <- c(1000L, 2000L, 5000L)
halb <- max(breiten) / 2
innen <- which(mitte[, 1] - halb >= xmin(clc) & mitte[, 1] + halb <= xmax(clc) &
                 mitte[, 2] - halb >= ymin(clc) & mitte[, 2] + halb <= ymax(clc))
stopifnot(length(innen) == 36, all(res(clc) == 100))
set.seed(42)
beispiele <- sort(sample.int(100, 6))
referenz_skala <- beispiele[beispiele %in% innen][1]
if (is.na(referenz_skala)) stop("Keine gezogene Beispielszene liegt vollständig im gemeinsamen Innenbereich.")
fenster <- function(k, breite) {
  xy <- mitte[k, ]; ext(xy[1] - breite/2, xy[1] + breite/2, xy[2] - breite/2, xy[2] + breite/2)
}
schema <- matrix(0, length(codes), length(codes), dimnames = list(codes, codes))
index <- which(upper.tri(schema, diag = TRUE), arr.ind = TRUE)
komponenten <- paste(codes[index[, 1]], codes[index[, 2]], sep = "_")
skalen_suche <- skalen_signaturen <- skalen_klassen <- skalen_grenzen <- list()
for (b in breiten) {
  n <- b / 100
  signaturen_b <- matrix(NA_real_, length(innen), length(komponenten),
                         dimnames = list(innen, komponenten))
  klassen_b <- matrix(0, length(innen), length(codes), dimnames = list(innen, codes))
  for (k in innen) {
    e <- fenster(k, b)
    m <- as.matrix(crop(clc, e), wide = TRUE)
    stopifnot(all(dim(m) == n), !anyNA(m))
    C <- get_coma(m, neighbourhood = 4, classes = codes)
    stopifnot(sum(C) / 2 == 2 * n * (n - 1))
    signaturen_b[as.character(k), ] <- as.numeric(get_cove(C, ordered = FALSE, normalization = "pdf"))
    klassen_b[as.character(k), ] <- vapply(codes, function(code) mean(m == code), numeric(1))
    skalen_grenzen[[length(skalen_grenzen) + 1]] <- data.frame(
      szene_id = k, breite_km = b/1000, x_m = mitte[k, 1], y_m = mitte[k, 2],
      xmin = xmin(e), xmax = xmax(e), ymin = ymin(e), ymax = ymax(e))
  }
  stopifnot(all(abs(rowSums(signaturen_b) - 1) < 1e-12))
  d <- vapply(innen, function(k) js_distanz(signaturen_b[as.character(referenz_skala), ],
                                          signaturen_b[as.character(k), ]), numeric(1))
  dc <- vapply(innen, function(k) js_distanz(klassen_b[as.character(referenz_skala), ],
                                           klassen_b[as.character(k), ]), numeric(1))
  rang <- integer(length(innen))
  andere <- which(innen != referenz_skala)
  rang[andere[order(round(d[andere], 12), innen[andere])]] <- seq_along(andere)
  skalen_suche[[as.character(b)]] <- data.frame(szene_id = innen, referenz_id = referenz_skala,
      breite_km = b/1000, flaeche_km2 = (b/1000)^2, n_clc = n^2,
      n_paare = 2 * n * (n - 1), d_nachbarschaft = d, d_klassen = dc, rang = rang,
      waldanteil = rowSums(klassen_b[, as.character(311:313), drop = FALSE]),
      ueberlappung_referenz =
        pmax(0, b - abs(mitte[innen, 1] - mitte[referenz_skala, 1])) *
        pmax(0, b - abs(mitte[innen, 2] - mitte[referenz_skala, 2])) / b^2)
  skalen_signaturen[[as.character(b)]] <- data.frame(szene_id = innen, breite_km = b/1000,
                                                    signaturen_b, check.names = FALSE)
  skalen_klassen[[as.character(b)]] <- data.frame(szene_id = innen, breite_km = b/1000,
                                                 klassen_b, check.names = FALSE)
  karte <- setValues(szenen, NA_real_); values(karte)[innen] <- d
  writeRaster(karte, file.path(ausgabe, paste0("corine_js_", b/1000, "km.tif")), overwrite = TRUE)
}
skalen <- do.call(rbind, skalen_suche)
write.csv(skalen, file.path(ausgabe, "corine_skalen_suche.csv"), row.names = FALSE)
write.csv(do.call(rbind, skalen_signaturen), file.path(ausgabe, "corine_skalen_signaturen.csv"), row.names = FALSE)
write.csv(do.call(rbind, skalen_klassen), file.path(ausgabe, "corine_skalen_klassen.csv"), row.names = FALSE)
write.csv(do.call(rbind, skalen_grenzen), file.path(ausgabe, "corine_skalen_fenster.csv"), row.names = FALSE)

# Die stärkste Rangverschiebung unter den gleichen 35 Vergleichszentren.
eins <- skalen_suche[["1000"]]; fuenf <- skalen_suche[["5000"]]
bewegung <- data.frame(szene_id = innen, rang_1km = eins$rang, rang_5km = fuenf$rang,
                        aenderung = fuenf$rang - eins$rang)
bewegung <- bewegung[bewegung$szene_id != referenz_skala, ]
bewegung <- bewegung[order(-abs(bewegung$aenderung), bewegung$szene_id), ]
beleg_skala <- bewegung$szene_id[1]
write.csv(bewegung, file.path(ausgabe, "corine_skalen_rangwechsel.csv"), row.names = FALSE)
write.csv(data.frame(referenz_id = referenz_skala, beleg_id = beleg_skala),
          file.path(ausgabe, "corine_skalen_beispiele.csv"), row.names = FALSE)

png(file.path(ausgabe, "corine_skalen_karten.png"), width = 2100, height = 1000, res = 210)
par(mfrow = c(1, 3), mar = c(2, 1, 3, 4))
for (b in breiten) {
  karte <- rast(file.path(ausgabe, paste0("corine_js_", b/1000, "km.tif")))
  plot(karte, axes = FALSE, col = hcl.colors(50, "YlOrRd", rev = TRUE), range = c(0, 1), colNA = "grey90",
       main = sprintf("%d × %d km · %d km²", b/1000, b/1000, (b/1000)^2))
  e <- fenster(referenz_skala, b)
  rect(xmin(e), ymin(e), xmax(e), ymax(e), lwd = 2)
  for (k in c(referenz_skala, beleg_skala)) text(mitte[k, 1], mitte[k, 2], k, font = 2, cex = 0.8)
}
dev.off()

png(file.path(ausgabe, "corine_skalen_rang.png"), width = 1800, height = 900, res = 180)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
for (typ in c("d_nachbarschaft", "rang")) {
  plot(1:3, rep(NA_real_, 3), type = "n", xlim = c(1, 3),
       ylim = if (typ == "rang") c(35, 1) else c(0, 1), xaxt = "n",
       xlab = "Auswertungsfenster", ylab = if (typ == "rang") "Rang unter 35 Vergleichsszenen" else "JS-Distanz zur Referenz 25",
       main = if (typ == "rang") "Ändert sich die Rangfolge?" else "Ändert sich der Abstand?")
  axis(1, at = 1:3, labels = c("1 × 1 km", "2 × 2 km", "5 × 5 km"))
  for (k in setdiff(innen, referenz_skala)) {
    zeile <- skalen[skalen$szene_id == k, ]
    lines(1:3, zeile[[typ]], col = adjustcolor("grey40", 0.2))
  }
  for (k in unique(c(beispiele[beispiele %in% innen & beispiele != referenz_skala], beleg_skala))) {
    zeile <- skalen[skalen$szene_id == k, ]
    farbe <- if (k == beleg_skala) "#AA3377" else if (k == 65) "#0077BB" else "#228833"
    lines(1:3, zeile[[typ]], type = "b", pch = 16, col = farbe, lwd = 1.5)
    text(3, zeile[[typ]][3], k, pos = 2, col = farbe, cex = 0.8)
  }
}
dev.off()

png(file.path(ausgabe, "corine_skalen_ausschnitte.png"), width = 1800, height = 1600, res = 180)
layout(matrix(c(1, 2, 3, 4, 5, 6, 7, 7, 7), nrow = 3, byrow = TRUE), heights = c(1, 1, 0.35))
for (k in c(referenz_skala, beleg_skala)) for (b in breiten) {
  par(mar = c(1, 1, 4, 1))
  d <- skalen$d_nachbarschaft[skalen$szene_id == k & skalen$breite_km == b/1000]
  rolle <- if (k == referenz_skala) "Referenz" else "Vergleich"
  corine_zeichnen(crop(clc, fenster(k, b)), legende,
                   main = sprintf("%s %d · %d × %d km\nd = %.3f", rolle, k, b/1000, b/1000, d))
}
par(mar = c(0, 1, 0, 1)); plot.new()
legend("center", legend = paste(legende$code, legende$bezeichnung), fill = legende$farbe,
       ncol = 2, bty = "n", cex = 0.75)
dev.off()
cat("Gemeinsame Zentren:", length(innen), "; Referenz:", referenz_skala, "; Beleg:", beleg_skala, "\n")
print(skalen[skalen$szene_id %in% c(referenz_skala, beleg_skala, 65, 74), ])
