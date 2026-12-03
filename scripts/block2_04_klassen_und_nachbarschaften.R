# Klassenanteile und Nachbarschaften derselben CORINE-Szenen vergleichen.
# Signaturen "composition" und "cove" nach Nowosad, jeweils Jensen-Shannon.
# https://jakubnowosad.com/motif/reference/lsp_signature.html
library(terra)
source("scripts/block2_hilfsfunktionen.R")
ausgabe <- "output/muster_10km"
anteile <- read.csv(file.path(ausgabe, "szenen_klassenanteile.csv"))
codes <- sort(unique(anteile$klasse))
komposition <- matrix(0, 100, length(codes), dimnames = list(1:100, codes))
komposition[cbind(anteile$szene_id, match(anteile$klasse, codes))] <- anteile$anteil
stopifnot(all(abs(rowSums(komposition) - 1) < 1e-12))
nachbarschaft <- read.csv(file.path(ausgabe, "corine_signaturen_breit.csv"), check.names = FALSE)
signaturmatrix <- as.matrix(nachbarschaft[, -1]); rownames(signaturmatrix) <- nachbarschaft$szene_id
referenz_id <- 18L
d_klassen <- js_matrix(komposition)
d_paare <- js_matrix(signaturmatrix)
vergleich <- data.frame(szene_id = 1:100, referenz_id = referenz_id,
                        d_klassen = d_klassen[as.character(referenz_id), ],
                        d_nachbarschaft = d_paare[as.character(referenz_id), ])
for (typ in c("klassen", "nachbarschaft")) {
  andere <- which(vergleich$szene_id != referenz_id)
  ordnung <- andere[order(round(vergleich[[paste0("d_", typ)]][andere], 12), andere)]
  rang <- integer(100); rang[ordnung] <- seq_along(ordnung)
  vergleich[[paste0("rang_", typ)]] <- rang
}
write.csv(vergleich, file.path(ausgabe, "corine_komposition_vergleich.csv"), row.names = FALSE)
andere <- vergleich$szene_id != referenz_id
rho <- cor(round(vergleich$d_klassen[andere], 12), round(vergleich$d_nachbarschaft[andere], 12), method = "spearman")
top5_klassen <- vergleich$szene_id[vergleich$rang_klassen %in% 1:5]
top5_paare <- vergleich$szene_id[vergleich$rang_nachbarschaft %in% 1:5]
write.csv(data.frame(referenz_id = referenz_id, spearman = rho,
                      gemeinsame_top5 = length(intersect(top5_klassen, top5_paare))),
          file.path(ausgabe, "corine_komposition_befund.csv"), row.names = FALSE)

# Ein kontrollierter Vergleich aus den realen Daten: gleiche Klassenanteile,
# unter diesen Paaren der größte verbleibende Nachbarschaftsabstand.
gleich <- which(upper.tri(d_klassen) & d_klassen < 1e-12 & d_paare > 1e-12, arr.ind = TRUE)
if (!nrow(gleich)) stop("Kein Szenenpaar mit gleichen Anteilen und unterschiedlicher Nachbarschaft vorhanden.")
gleich <- gleich[order(-d_paare[gleich], gleich[, 1], gleich[, 2]), , drop = FALSE]
paar_ids <- as.integer(gleich[1, ])
stopifnot(isTRUE(all.equal(unname(komposition[paar_ids[1], ]), unname(komposition[paar_ids[2], ]))))
write.csv(data.frame(szene_a = paar_ids[1], szene_b = paar_ids[2],
                      d_klassen = d_klassen[paar_ids[1], paar_ids[2]],
                      d_nachbarschaft = d_paare[paar_ids[1], paar_ids[2]]),
          file.path(ausgabe, "corine_komposition_paar.csv"), row.names = FALSE)
write.csv(data.frame(szene_id = 1:100, komposition, check.names = FALSE),
          file.path(ausgabe, "corine_komposition_signaturen.csv"), row.names = FALSE)

png(file.path(ausgabe, "corine_komposition_xy.png"), width = 1800, height = 900, res = 180)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
plot(vergleich$d_klassen, vergleich$d_nachbarschaft, pch = 16, col = "grey65",
     xlim = c(0, 1), ylim = c(0, 1), xlab = "JS-Distanz der Klassenanteile",
     ylab = "JS-Distanz der Nachbarschaften", main = "Beide Suchen zur Referenz 18")
for (k in c(8, 25, 65)) {
  points(vergleich$d_klassen[k], vergleich$d_nachbarschaft[k], pch = 16, col = "#0077BB")
  text(vergleich$d_klassen[k], vergleich$d_nachbarschaft[k], k, pos = if (k == 65) 2 else 4, cex = 0.8)
}
plot(vergleich$rang_klassen[andere], vergleich$rang_nachbarschaft[andere], pch = 16, col = "grey55",
     xlab = "Rang nach Klassenanteilen", ylab = "Rang nach Nachbarschaften", main = sprintf("Rangvergleich · Spearman %.4f", rho))
abline(0, 1, col = "grey75", lty = 2)
dev.off()

legende <- read.csv("data/muster_10km/clc_legende.csv", stringsAsFactors = FALSE)
clc <- rast(file.path(ausgabe, "corine_100m.tif"))
szenen <- rast(file.path(ausgabe, "szenen_ids.tif"))
png(file.path(ausgabe, "corine_gleiche_anteile.png"), width = 1800, height = 900, res = 180)
par(mfrow = c(1, 3), mar = c(2, 1, 3, 1))
for (k in paar_ids) {
  xy <- xyFromCell(szenen, k)
  fenster <- ext(xy[1] - 500, xy[1] + 500, xy[2] - 500, xy[2] + 500)
  corine_zeichnen(crop(clc, fenster), legende, main = paste("Szene", k, "· 1 km²"))
}
besetzt <- colSums(signaturmatrix[as.character(paar_ids), , drop = FALSE]) > 0
par(mar = c(5, 4, 3, 1))
barplot(signaturmatrix[as.character(paar_ids), besetzt, drop = FALSE] * 180,
        beside = TRUE, col = c("#0077BB", "#EE7733"),
        names.arg = gsub("_", "–", colnames(signaturmatrix)[besetzt]), las = 2,
        cex.names = 0.85, ylab = "Anzahl der Zellpaare", ylim = c(0, 195), main = "Je 180 Nachbarschaftspaare")
legend("topleft", legend = paste("Szene", paar_ids), fill = c("#0077BB", "#EE7733"), bty = "n", cex = 0.8)
dev.off()
cat("Rangkorrelation:", rho, "; gemeinsame Top 5:", length(intersect(top5_klassen, top5_paare)), "\n")
cat("Paar mit gleichen Klassenanteilen:", paar_ids, "; JS-Nachbarschaftsdistanz:", d_paare[paar_ids[1], paar_ids[2]], "\n")
