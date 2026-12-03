# WS11: separater Aufruf nach Installation von OTB und link2GI.
library(terra)
library(link2GI)
stopifnot(file.exists("output/otb/eingabe.tif"))
gili <- linkOTB()
if (!isTRUE(gili$exist)) stop("OTB wurde nicht gefunden. Installation aus WS11 prüfen.")
cmd <- parseOTBFunction(algo = "BandMathX", gili = gili)
cmd$help <- NULL
cmd$il <- normalizePath("output/otb/eingabe.tif")
cmd$out <- c(file.path(normalizePath("output/otb"), "standardisiert.tif"), "float")
cmd$exp <- readLines("output/otb/ausdruck.txt")
runOTB(cmd, gili = gili)
referenz <- rast("output/otb/referenz_r.tif")
ergebnis <- rast("output/otb/standardisiert.tif")
stopifnot(compareGeom(referenz, ergebnis))
write.csv(data.frame(band = names(referenz),
                      max_abs_differenz = global(abs(referenz - ergebnis), "max", na.rm = TRUE)[, 1]),
          "output/otb/vergleich.csv", row.names = FALSE)
