wald_variablen <- c("B02", "B03", "B04", "B05", "B06", "B07", "B08", "B11", "B12", "NDVI")

wald_eingabe <- function(gebiet) {
  bezug <- read.csv("data/waldaufnahmen.csv")
  b <- bezug[bezug$gebiet == gebiet, , drop = FALSE]
  stopifnot(nrow(b) == 1, b$produkt == "Sentinel-2 L2A",
            identical(unname(tools::md5sum(b$datei)), b$md5))
  x <- terra::rast(b$datei)
  stopifnot(identical(names(x), wald_variablen), !terra::is.lonlat(x),
            all(terra::res(x) == 10))
  x
}

wald_guete <- function(vorhersage, referenz, klassen) {
  vorhersage <- factor(vorhersage, levels = klassen)
  referenz <- factor(referenz, levels = klassen)
  stopifnot(length(referenz) > 0, !anyNA(referenz), !anyNA(vorhersage))
  cm <- caret::confusionMatrix(vorhersage, referenz)
  t <- cm$table
  korrekt <- diag(t)
  nach_klasse <- data.frame(
    klasse = klassen, referenzpunkte = as.numeric(colSums(t)),
    vorhergesagte_punkte = as.numeric(rowSums(t)), korrekt = as.numeric(korrekt),
    produzentengenauigkeit = ifelse(colSums(t) > 0, korrekt / colSums(t), NA_real_),
    nutzergenauigkeit = ifelse(rowSums(t) > 0, korrekt / rowSums(t), NA_real_),
    f1 = ifelse(rowSums(t) + colSums(t) > 0,
                2 * korrekt / (rowSums(t) + colSums(t)), NA_real_))
  list(matrix = cm$table, klassen = nach_klasse,
       gesamt = data.frame(n = length(referenz),
                            accuracy = unname(cm$overall["Accuracy"]),
                            kappa = unname(cm$overall["Kappa"])))
}

wald_guete_speichern <- function(g, ordner) {
  dir.create(ordner, recursive = TRUE, showWarnings = FALSE)
  write.csv(as.data.frame.matrix(g$matrix), file.path(ordner, "konfusionsmatrix.csv"))
  write.csv(g$klassen, file.path(ordner, "klassenguete.csv"), row.names = FALSE)
  write.csv(g$gesamt, file.path(ordner, "gesamtguete.csv"), row.names = FALSE)
  png(file.path(ordner, "konfusionsmatrix.png"), width = 1400, height = 1300, res = 150)
  par(mar = c(9, 9, 4, 2))
  n <- nrow(g$matrix)
  image(seq_len(n), seq_len(n), t(g$matrix[n:1, , drop = FALSE]),
        axes = FALSE, col = hcl.colors(30, "Blues"),
        xlab = "", ylab = "", main = "Zurückgehaltene Punkte: Vorhersage und Referenz")
  axis(1, seq_len(n), colnames(g$matrix), las = 2)
  axis(2, seq_len(n), rev(rownames(g$matrix)), las = 2)
  mtext("Referenzklasse", side = 1, line = 7)
  mtext("Vorhergesagte Klasse", side = 2, line = 7)
  for (i in seq_len(n)) for (j in seq_len(n)) {
    text(j, n + 1 - i, g$matrix[i, j],
         col = if (g$matrix[i, j] > max(g$matrix) * 0.6) "white" else "black")
  }
  dev.off()
}

wald_karte <- function(x, modell, klassen, datei) {
  pred <- terra::predict(x, modell, na.rm = TRUE,
                         fun = function(model, data) as.integer(predict(model, data, type = "raw")))
  names(pred) <- "Klasse"
  levels(pred) <- data.frame(ID = seq_along(klassen), Type = klassen)
  terra::writeRaster(pred, datei, datatype = "INT1U", overwrite = TRUE)
  pred
}

# Exakte LPD: Anzahl der Trainingspunkte innerhalb des CAST-Grenzwerts.
# Blockweise Matrixrechnung vermeidet einen neuen Nachbarschaftsbaum je Pixel.
wald_lpd <- function(x, td, blockgroesse = 512L) {
  werte <- terra::values(x[[td$variables]], mat = TRUE)
  ok <- which(rowSums(is.finite(werte)) == ncol(werte))
  train <- scale(as.matrix(td$train[, td$variables, drop = FALSE]),
                  center = td$scaleparam$`scaled:center`, scale = td$scaleparam$`scaled:scale`)
  gewichte <- vapply(seq_len(ncol(train)), function(j) as.numeric(unlist(td$weight[j])), numeric(1))
  train <- sweep(train, 2, gewichte, "*")
  train_norm <- rowSums(train^2)
  radius2 <- (td$threshold * td$trainDist_avrgmean)^2
  lpd <- rep(NA_real_, nrow(werte))
  bloecke <- split(ok, ceiling(seq_along(ok) / blockgroesse))
  for (i in seq_along(bloecke)) {
    zeilen <- bloecke[[i]]
    neu <- scale(werte[zeilen, , drop = FALSE], center = td$scaleparam$`scaled:center`,
                   scale = td$scaleparam$`scaled:scale`)
    neu <- sweep(neu, 2, gewichte, "*")
    distanz2 <- outer(rowSums(neu^2), train_norm, "+") - 2 * tcrossprod(neu, train)
    lpd[zeilen] <- rowSums(pmax(distanz2, 0) < radius2)
    if (i %% 50 == 0) message("LPD: ", i, " / ", length(bloecke), " Blöcke")
  }
  out <- terra::setValues(x[[1]], lpd)
  names(out) <- "LPD"
  out
}
