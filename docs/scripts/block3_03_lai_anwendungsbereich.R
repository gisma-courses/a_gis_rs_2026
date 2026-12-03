# WS09: AOA und Vorhersage auf gemeinsamer Zellmenge, ein Prädiktor entfällt.
library(terra)
library(CAST)
library(caret)
source("scripts/block3_hilfsfunktionen.R")
z <- "output/lai"
d <- readRDS(file.path(z, "training.rds"))
faltungen <- readRDS(file.path(z, "faltungen.rds"))$raum
x <- lai_praediktoren()
variablen <- read.csv(file.path(z, "praediktoren.csv"))$praediktor
entfernen <- "NDVI"
stopifnot(entfernen %in% variablen, length(variablen) - 1 >= 3)
gueltig <- sum(!is.na(x[[variablen]])) == length(variablen)
modelle <- list(voll = readRDS(file.path(z, "rf_raum.rds")),
                 ohne_ndvi = lai_rf(d, setdiff(variablen, entfernen), faltungen))
vergleich <- aoa_karten <- list()
for (typ in names(modelle)) {
  v <- if (typ == "voll") variablen else setdiff(variablen, entfernen)
  m <- modelle[[typ]]
  raster <- mask(x[[v]], gueltig, maskvalues = 0)
  pred <- predict(raster, m, na.rm = TRUE)
  a <- aoa(raster, m, LPD = FALSE, verbose = FALSE)
  writeRaster(pred, file.path(z, paste0("lai_rf_", typ, ".tif")), overwrite = TRUE)
  writeRaster(a$DI, file.path(z, paste0("di_", typ, ".tif")), overwrite = TRUE)
  writeRaster(a$AOA, file.path(z, paste0("aoa_", typ, ".tif")), overwrite = TRUE)
  aoa_karten[[typ]] <- a$AOA
  cv <- lai_fehler(m); cv <- cv[cv$faltung == "gesamt", ]
  vergleich[[typ]] <- data.frame(variante = typ, entfernt = if (typ == "voll") "" else entfernen,
      n_praediktoren = length(v), mtry = 3, rmse = cv$rmse, mae = cv$mae, bias = cv$bias,
      aoa_anteil = global(a$AOA, "sum", na.rm = TRUE)[1, 1] / global(gueltig, "sum", na.rm = TRUE)[1, 1])
  saveRDS(m, file.path(z, paste0("modell_", typ, ".rds")))
}
# -1: AOA entfällt, 0: gleich, +1: AOA kommt hinzu.
writeRaster(aoa_karten$ohne_ndvi - aoa_karten$voll, file.path(z, "aoa_aenderung.tif"), overwrite = TRUE)
write.csv(do.call(rbind, vergleich), file.path(z, "aoa_vergleich.csv"), row.names = FALSE)
writeLines(capture.output(sessionInfo()), file.path(z, "sessionInfo.txt"))
