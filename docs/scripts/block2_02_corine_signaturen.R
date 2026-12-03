# CORINE im Burgwald: Nachbarschaftstabelle -> Kookkurrenzvektor -> Signatur.
# Verfahren nach Jakub Nowosad, EON Summer School 2024 und comat.
# https://jakubnowosad.com/eon2024/
# https://jakubnowosad.com/comat/reference/get_cove.html
# Im Projektordner ausführen. Verwendet nur das lokale CORINE-Raster.
library(terra)
library(comat)

# 1. Gleiche Klassen und Fenster wie im Einstieg -----------------------
datenordner <- "data/muster_10km"
ausgabe <- "output/muster_10km"
dir.create(ausgabe, recursive = TRUE, showWarnings = FALSE)
legende <- read.csv(file.path(datenordner, "clc_legende.csv"), stringsAsFactors = FALSE)
codes <- sort(legende$code)
klassen <- classify(rast(file.path(datenordner, "corine_2018_100m.tif")),
                    cbind(legende$rasterwert, legende$code), others = NA)
stopifnot(nrow(klassen) == 100, ncol(klassen) == 100, all(res(klassen) == 100),
          !anyNA(values(klassen)),
          identical(unname(as.vector(ext(klassen))), c(481000, 491000, 5639000, 5649000)),
          same.crs(klassen, "EPSG:32632"))
szenen <- rast(nrows = 10, ncols = 10, extent = ext(klassen), crs = crs(klassen))
set.seed(42)
beispiele <- sort(sample.int(100, 6))
grenzen <- function(k) {
  xy <- xyFromCell(szenen, k)
  ext(xy[1] - 500, xy[1] + 500, xy[2] - 500, xy[2] + 500)
}

# 2. Alle sieben Klassen bleiben auch bei lokal fehlenden Klassen erhalten.
# get_coma zählt jedes Nachbarschaftspaar in beiden Leserichtungen.
# get_cove(ordered = FALSE) fasst es zu einem ungerichteten Paar zusammen.
# Die Reihenfolge entspricht dem oberen Dreieck, spaltenweise mit Diagonale.
schema <- matrix(0, length(codes), length(codes), dimnames = list(codes, codes))
index <- which(upper.tri(schema, diag = TRUE), arr.ind = TRUE)
paare <- data.frame(klasse_a = codes[index[, 1]], klasse_b = codes[index[, 2]])
paare$komponente <- paste(paare$klasse_a, paare$klasse_b, sep = "_")
matrizen <- vector("list", 100)
tabellen <- signaturen <- pruefung <- vector("list", 100)
for (k in seq_len(100)) {
  m <- as.matrix(crop(klassen, grenzen(k)), wide = TRUE)
  C <- get_coma(m, neighbourhood = 4, classes = codes)
  n <- as.numeric(get_cove(C, ordered = FALSE, normalization = "none"))
  p <- as.numeric(get_cove(C, ordered = FALSE, normalization = "pdf"))

  # Offene 10-x-10-Fenster enthalten 90 horizontale und 90 vertikale Paare.
  # Über die Fenstergrenze hinweg wird keine Nachbarschaft gezählt.
  stopifnot(all(dim(m) == c(10, 10)), isTRUE(all.equal(C, t(C))),
            sum(C) == 360, sum(n) == 180, length(p) == 28,
            all(p >= 0), abs(sum(p) - 1) < 1e-12)
  # Den Übergang zur Signatur explizit gegen die Paketfunktion prüfen.
  einfach <- C
  diag(einfach) <- diag(einfach) / 2
  explizit <- einfach[upper.tri(einfach, diag = TRUE)]
  stopifnot(isTRUE(all.equal(n, as.numeric(explizit))))

  tab <- expand.grid(klasse_i = codes, klasse_j = codes)
  tab$anzahl <- as.vector(C)
  tab$anteil <- as.vector(C / sum(C))
  tabellen[[k]] <- data.frame(szene_id = k, tab)
  signaturen[[k]] <- data.frame(szene_id = k, paare, anzahl_paare = n, anteil = p)
  matrizen[[k]] <- C

  # H und U aus derselben Tabelle wie die bereits verwendeten IT-Kennzahlen.
  P <- C / sum(C)
  rand <- rowSums(P)
  H <- -sum(rand[rand > 0] * log2(rand[rand > 0]))
  unabhaengig <- outer(rand, rand)
  besetzt <- P > 0
  I <- sum(P[besetzt] * log2(P[besetzt] / unabhaengig[besetzt]))
  U <- if (H < 1e-12) NA_real_ else I / H
  pruefung[[k]] <- data.frame(szene_id = k, n_paare = sum(n),
                              signatursumme = sum(p),
                              anteil_gleiche_klasse = sum(diag(C)) / sum(C),
                              ent_bits = H, relmutinf = U)
}
nachbarschaften <- do.call(rbind, tabellen)
signaturen_lang <- do.call(rbind, signaturen)
kontrolle <- do.call(rbind, pruefung)
signaturmatrix <- do.call(rbind, lapply(signaturen, function(s) s$anteil))
colnames(signaturmatrix) <- paare$komponente
write.csv(nachbarschaften, file.path(ausgabe, "corine_nachbarschaften.csv"), row.names = FALSE)
write.csv(signaturen_lang, file.path(ausgabe, "corine_signaturen.csv"), row.names = FALSE)
write.csv(data.frame(szene_id = 1:100, signaturmatrix, check.names = FALSE),
          file.path(ausgabe, "corine_signaturen_breit.csv"), row.names = FALSE)
write.csv(kontrolle, file.path(ausgabe, "corine_signatur_kontrolle.csv"), row.names = FALSE)
if (file.exists(file.path(ausgabe, "szenen_kennwerte.csv"))) {
  kennwerte <- read.csv(file.path(ausgabe, "szenen_kennwerte.csv"))
  stopifnot(identical(kennwerte$szene_id, kontrolle$szene_id),
            isTRUE(all.equal(kennwerte$ent_bits, kontrolle$ent_bits, tolerance = 1e-10)),
            isTRUE(all.equal(kennwerte$relmutinf, kontrolle$relmutinf, tolerance = 1e-10)))
}

# 3. Derselbe Übergang an den realen Waldszenen 25 und 65 ----------------
zeichne_szene <- function(k) {
  r <- crop(klassen, grenzen(k))
  r <- classify(r, cbind(legende$code, seq_len(nrow(legende))), others = NA)
  plot(r, col = legende$farbe, breaks = seq(0.5, nrow(legende) + 0.5),
       legend = FALSE, axes = FALSE, main = paste("Szene", k, "· 1 km²"))
  abline(v = seq(xmin(r), xmax(r), 100), h = seq(ymin(r), ymax(r), 100),
         col = adjustcolor("black", 0.15), lwd = 0.4)
}
wald <- which(codes %in% 311:313)
waldpaare <- which(paare$klasse_a %in% 311:313 & paare$klasse_b %in% 311:313)
png(file.path(ausgabe, "corine_signatur_weg.png"), width = 2100, height = 1500, res = 250)
par(oma = c(1, 0, 0, 0))
layout(matrix(1:6, nrow = 2, byrow = TRUE), widths = c(1, 1, 1.4))
for (k in c(25, 65)) {
  par(mar = c(1, 1, 3, 1))
  zeichne_szene(k)
  par(mar = c(5.5, 4, 3, 1))
  C <- matrizen[[k]][wald, wald]
  image(1:3, 1:3, t(C[3:1, ]), col = hcl.colors(30, "Blues", rev = TRUE),
        zlim = c(0, 300), axes = FALSE, xlab = "Nachbarklasse j", ylab = "Klasse i",
        main = "Nachbarschaftstabelle C")
  axis(1, at = 1:3, labels = codes[wald])
  axis(2, at = 1:3, labels = rev(codes[wald]), las = 1)
  for (i in 1:3) for (j in 1:3) {
    text(j, 4 - i, C[i, j], col = if (C[i, j] > 170) "white" else "black", cex = 1.1)
  }
  mtext("Beide Leserichtungen · Summe 360", side = 1, line = 4.5, cex = 0.7)
  par(mar = c(5.5, 4, 3, 1))
  barplot(signaturmatrix[k, waldpaare], names.arg = gsub("_", "–", paare$komponente[waldpaare]),
          las = 2, col = "#4477AA", ylim = c(0, 0.8), ylab = "Anteil der 180 Paare",
          main = "Normierte Signatur p", cex.names = 0.8)
  mtext("Waldpaare · weitere 22 Komponenten = 0", side = 1, line = 4.5, cex = 0.7)
}
dev.off()

# Alle 28 Komponenten zeigen, einschließlich der in einzelnen Szenen fehlenden.
png(file.path(ausgabe, "corine_signaturen.png"), width = 2100, height = 1100, res = 240)
layout(matrix(1:2, nrow = 1), widths = c(12, 2))
par(mar = c(7, 5, 3, 0.5))
farben <- colorRampPalette(c("white", "#4477AA", "#002244"))(100)
z <- t(signaturmatrix[rev(beispiele), ])
image(1:28, 1:6, z, col = farben, zlim = c(0, 1), axes = FALSE,
      xlab = "", ylab = "", main = "Gleiche 28 Klassenpaare für alle Szenen")
axis(1, at = 1:28, labels = gsub("_", "–", paare$komponente), las = 2, cex.axis = 0.85)
text(0, 1:6, labels = paste("Szene", rev(beispiele)), adj = 1, xpd = NA, cex = 0.85)
abline(v = seq(0.5, 28.5, 1), h = seq(0.5, 6.5, 1), col = "grey85", lwd = 0.5)
for (i in 1:28) for (j in 1:6) {
  if (z[i, j] > 0) text(i, j, sprintf("%.0f", 100 * z[i, j]), cex = 0.65,
                        col = if (z[i, j] > 0.45) "white" else "black")
}
par(mar = c(7, 0.5, 3, 3))
image(1, seq(0, 1, length.out = 100), matrix(seq(0, 1, length.out = 100), nrow = 1),
      col = farben, zlim = c(0, 1), axes = FALSE, xlab = "", ylab = "")
axis(4, at = c(0, 0.5, 1), las = 1)
mtext("Anteil", side = 3, line = 0.5, cex = 0.8)
dev.off()
writeLines(capture.output(sessionInfo()), file.path(ausgabe, "sessionInfo_signaturen.txt"))
cat("100 CORINE-Signaturen mit je 28 Komponenten und Summe 1 berechnet.\n")
print(kontrolle[kontrolle$szene_id %in% c(25, 65), ])
print(signaturen_lang[signaturen_lang$szene_id %in% c(25, 65) & signaturen_lang$anzahl_paare > 0, ])
