# WS05/06: zusammenhängende Regionen mit ähnlichen NDVI-Verläufen bilden.
# Eingabe: output/ndvi_reihe.tif und output/ndvi_banddaten.csv aus block1_04_ndvi_berechnen.R.
# Ausgabe: output/ndvi_segmente/niveau_alle/; Varianten für Form und Ausgangsbild.
library(terra)
library(sf)
library(supercells)

# Alle Termine ("alle") oder nur das Ausgangsbild ("start") für die Grenzen.
# Zentrierung betont die Form der Reihe gegenüber ihrem mittleren Niveau.
ndvi_segmentieren <- function(zentrieren = FALSE, abgrenzung = "alle") {
  stopifnot(abgrenzung %in% c("alle", "start"), !(zentrieren && abgrenzung == "start"))
  parameter <- data.frame(variante = c("k25_c01", "k50_c01", "k25_c05"),
                          k = c(25, 50, 25), compactness = c(0.1, 0.1, 0.5))
  x <- rast("output/ndvi_reihe.tif")
  b <- read.csv("output/ndvi_banddaten.csv")
  b$datum <- as.Date(b$datum)
  stopifnot(nlyr(x) == nrow(b), nlyr(x) >= 2, !is.lonlat(x),
            all(b$band == seq_len(nrow(b))), !anyNA(b$datum), !anyDuplicated(b$datum))
  o <- order(b$datum)
  x <- x[[o]]
  b <- b[o, , drop = FALSE]
  names(x) <- paste0("NDVI_", format(b$datum, "%Y%m%d"))
  # Alle Termine werden auf genau denselben gültigen Pixeln ausgewertet.
  gemeinsam <- sum(!is.na(x)) == nlyr(x)
  x <- mask(x, gemeinsam, maskvalues = 0)
  n <- global(gemeinsam, "sum", na.rm = TRUE)[1, 1]
  if (!is.finite(n) || n < max(parameter$k) * 10) {
    stop("Zu wenige gemeinsame Pixel: Bildauswahl, Gebiet oder Segmentzahl prüfen.")
  }
  merkmale <- if (abgrenzung == "start") x[[1]] else if (zentrieren) x - mean(x) else x
  z <- file.path("output/ndvi_segmente", paste0(if (zentrieren) "form" else "niveau", "_", abgrenzung))
  dir.create(z, recursive = TRUE, showWarnings = FALSE)
  write.csv(b, file.path(z, "banddaten.csv"), row.names = FALSE)
  writeRaster(gemeinsam, file.path(z, "gemeinsame_pixel.tif"), overwrite = TRUE)
  v <- values(x, mat = TRUE)
  statistik <- vergleich <- list()

  # 2. Segmentieren; alle Varianten anhand der ursprünglichen NDVI-Werte bewerten.
  for (i in seq_len(nrow(parameter))) {
    name <- parameter$variante[i]
    # Leere Rasterränder entfernen; die gemeinsame Zellmenge bleibt erhalten.
    s <- supercells(trim(merkmale), k = parameter$k[i], compactness = parameter$compactness[i])
    s$segment_id <- seq_len(nrow(s))
    ids <- rasterize(vect(s), x[[1]], field = "segment_id", background = NA, touches = FALSE)
    id <- values(ids, mat = FALSE)
    gueltig <- rowSums(is.finite(v)) == nlyr(x)
    if (any(gueltig & is.na(id))) stop("Segmentierung deckt gemeinsame Pixel nicht vollständig ab.")
    tab <- do.call(rbind, lapply(sort(unique(id[gueltig])), function(k) {
      a <- v[gueltig & !is.na(id) & id == k, , drop = FALSE]
      data.frame(segment_id = k, datum = b$datum, n_pixel = nrow(a),
                 ndvi = colMeans(a),
                 sd = if (nrow(a) > 1) apply(a, 2, sd) else rep(NA_real_, nlyr(x)),
                 varianz = colMeans(sweep(a, 2, colMeans(a))^2))
    }))
    tab$variante <- name
    statistik[[name]] <- tab
    # Änderungen auf denselben Pixeln und denselben Grenzen, letzter minus erster Termin.
    aenderung <- do.call(rbind, lapply(unique(tab$segment_id), function(k) {
      d <- tab[tab$segment_id == k, ]
      data.frame(segment_id = k, n_pixel = d$n_pixel[1],
                 ndvi_start = d$ndvi[1], ndvi_ende = d$ndvi[nrow(d)],
                 delta_ndvi = d$ndvi[nrow(d)] - d$ndvi[1])
    }))
    s <- merge(s, aenderung, by = "segment_id", all.x = TRUE, sort = FALSE)
    st_write(s, file.path(z, paste0(name, ".gpkg")), delete_dsn = TRUE, quiet = TRUE)
    writeRaster(ids, file.path(z, paste0(name, "_ids.tif")), overwrite = TRUE)
    vergleich[[name]] <- data.frame(variante = name, k = parameter$k[i],
        compactness = parameter$compactness[i], n_segmente = nrow(aenderung), n_pixel = n,
        innere_varianz = weighted.mean(tab$varianz, tab$n_pixel))
    # Die am stärksten zunehmende und abnehmende Region sowie eine mittlere zeigen.
    reihenfolge <- aenderung$segment_id[order(aenderung$delta_ndvi)]
    auswahl <- unique(reihenfolge[c(1, ceiling(length(reihenfolge) / 2), length(reihenfolge))])
    png(file.path(z, paste0(name, "_verlaeufe.png")), width = 1100, height = 750)
    plot(range(b$datum), c(-1, 1), type = "n", xlab = "Aufnahmedatum", ylab = "Mittlerer NDVI", main = name)
    for (j in seq_along(auswahl)) {
      d <- tab[tab$segment_id == auswahl[j], ]
      lines(d$datum, d$ndvi, type = "b", col = j, pch = j)
    }
    legend("bottomleft", paste("Segment", auswahl), col = seq_along(auswahl), lty = 1,
           pch = seq_along(auswahl), bty = "n")
    dev.off()
  }
  write.csv(do.call(rbind, statistik), file.path(z, "segment_verlaeufe.csv"), row.names = FALSE)
  write.csv(do.call(rbind, vergleich), file.path(z, "variantenvergleich.csv"), row.names = FALSE)
  writeLines(capture.output(sessionInfo()), file.path(z, "sessionInfo.txt"))
  print(do.call(rbind, vergleich))
}

# Projektstart mit der Ausgangsvariante. Weitere Läufe etwa mit
# ndvi_segmentieren(zentrieren = TRUE) oder ndvi_segmentieren(abgrenzung = "start").
ndvi_segmentieren()
