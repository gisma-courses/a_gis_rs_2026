# CORINE-Signaturen mit Jensen-Shannon vergleichen.
# Voraussetzung: block2_02_corine_signaturen.R. Alle Dateien liegen im entpackten Projekt.
source("scripts/block2_hilfsfunktionen.R")
library(terra)
ausgabe <- "output/muster_10km"
signaturdaten <- read.csv(file.path(ausgabe, "corine_signaturen_breit.csv"), check.names = FALSE)
signaturmatrix <- as.matrix(signaturdaten[, -1])
rownames(signaturmatrix) <- signaturdaten$szene_id
stopifnot(nrow(signaturmatrix) == 100, ncol(signaturmatrix) == 28)
set.seed(42)
beispiele <- sort(sample.int(100, 6))
referenz_id <- beispiele[1]
referenz <- signaturmatrix[as.character(referenz_id), ]

# Nullanteile bleiben erhalten. Nur positive Anteile tragen zum Logarithmus bei.
distanzen <- js_matrix(signaturmatrix)
beitragsmatrix <- t(vapply(seq_len(nrow(signaturmatrix)), function(i) {
  js_beitraege(referenz, signaturmatrix[i, ])
}, numeric(ncol(signaturmatrix))))
colnames(beitragsmatrix) <- colnames(signaturmatrix)
suche_js <- data.frame(szene_id = signaturdaten$szene_id,
                        js_divergenz = rowSums(beitragsmatrix),
                        js_distanz = distanzen[as.character(referenz_id), ])
suche_js <- suche_js[order(round(suche_js$js_distanz, 12), suche_js$szene_id), ]
suche_js$rang <- NA_integer_
suche_js$rang[suche_js$szene_id != referenz_id] <- seq_len(99)
suche_js$rang[suche_js$szene_id == referenz_id] <- 0L
suche_js$referenz_id <- referenz_id
stopifnot(all(is.finite(distanzen)), all(distanzen >= 0 & distanzen <= 1 + 1e-12),
          all(diag(distanzen) == 0), isTRUE(all.equal(distanzen, t(distanzen))),
          max(abs(suche_js$js_divergenz - suche_js$js_distanz^2)) < 1e-12)
write.csv(suche_js, file.path(ausgabe, "corine_js_suche.csv"), row.names = FALSE)
write.csv(data.frame(szene_id = signaturdaten$szene_id, distanzen, check.names = FALSE),
          file.path(ausgabe, "corine_js_matrix.csv"), row.names = FALSE)
beitraege <- data.frame(referenz_id = referenz_id,
                         szene_id = rep(signaturdaten$szene_id, each = ncol(signaturmatrix)),
                         komponente = rep(colnames(signaturmatrix), times = nrow(signaturmatrix)),
                         p_referenz = rep(referenz, times = nrow(signaturmatrix)),
                         p_szene = as.vector(t(signaturmatrix)),
                         beitrag_divergenz = as.vector(t(beitragsmatrix)))
write.csv(beitraege, file.path(ausgabe, "corine_js_beitraege.csv"), row.names = FALSE)
cat("Jensen-Shannon-Distanz zur Referenzszene", referenz_id, "berechnet.\n")
print(head(suche_js, 6))
print(tail(suche_js, 3))

# 2. Suchergebnis räumlich prüfen --------------------------------------
legende <- read.csv("data/muster_10km/clc_legende.csv", stringsAsFactors = FALSE)
klassen <- rast(file.path(ausgabe, "corine_100m.tif"))
szenen <- rast(file.path(ausgabe, "szenen_ids.tif"))
mitte <- xyFromCell(szenen, 1:100)
andere <- suche_js[suche_js$szene_id != referenz_id, ]
nah_id <- andere$szene_id[1]
fern_id <- andere$szene_id[order(-round(andere$js_distanz, 12), andere$szene_id)][1]
beleg_ids <- c(referenz_id, nah_id, fern_id)
beleg_farbe <- c("#222222", "#0077BB", "#AA3377")
karte_js <- setValues(szenen, suche_js$js_distanz[match(1:100, suche_js$szene_id)])
writeRaster(karte_js, file.path(ausgabe, "corine_js_distanz.tif"), overwrite = TRUE)
write.csv(suche_js[match(beleg_ids, suche_js$szene_id), ],
          file.path(ausgabe, "corine_js_beispiele.csv"), row.names = FALSE)
png(file.path(ausgabe, "corine_js_suche.png"), width = 1800, height = 950, res = 180)
par(mfrow = c(1, 2), mar = c(2, 2, 3, 5))
plot(karte_js, axes = FALSE, col = hcl.colors(50, "YlOrRd", rev = TRUE), range = c(0, 1),
     main = paste("JS-Distanz zur Szene", referenz_id))
for (i in seq_along(beleg_ids)) {
  k <- beleg_ids[i]
  points(mitte[k, 1], mitte[k, 2], pch = 21, bg = beleg_farbe[i], col = "white", cex = 1.4)
  text(mitte[k, 1], mitte[k, 2], k, pos = if (k == 8) 1 else 3, cex = 0.85)
}
par(mar = c(4, 4, 3, 1))
plot(andere$rang, andere$js_distanz, type = "b", pch = 16, cex = 0.5, col = "grey55",
     ylim = c(0, 1), xlab = "Rang der 99 weiteren Szenen", ylab = "JS-Distanz", main = "Geordnete Suche")
for (i in 2:3) {
  row <- andere[andere$szene_id == beleg_ids[i], ]
  points(row$rang, row$js_distanz, pch = 16, col = beleg_farbe[i], cex = 1.2)
  text(row$rang, row$js_distanz, row$szene_id, pos = if (i == 2) 4 else 2, cex = 0.85)
}
dev.off()

png(file.path(ausgabe, "corine_js_beispiele.png"), width = 1800, height = 1050, res = 180)
layout(matrix(c(1, 2, 3, 4, 4, 4), nrow = 2, byrow = TRUE), heights = c(1, 0.32))
for (i in seq_along(beleg_ids)) {
  k <- beleg_ids[i]
  xy <- mitte[k, ]
  fenster <- ext(xy[1] - 500, xy[1] + 500, xy[2] - 500, xy[2] + 500)
  par(mar = c(1, 1, 4, 1))
  d <- suche_js$js_distanz[match(k, suche_js$szene_id)]
  rolle <- c("Referenz", "Nächster Treffer", "Ein maximaler Abstand")[i]
  corine_zeichnen(crop(klassen, fenster), legende,
                   main = sprintf("%s · Szene %d\nd = %.3f", rolle, k, d))
}
par(mar = c(0, 1, 0, 1)); plot.new()
legend("center", legend = paste(legende$code, legende$bezeichnung), fill = legende$farbe,
       ncol = 2, bty = "n", cex = 0.75)
dev.off()
