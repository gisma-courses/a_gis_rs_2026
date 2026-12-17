# WS11: separater Aufruf nach Installation von OTB und link2GI.
library(terra)
library(link2GI)
stopifnot(file.exists("output/otb/eingabe.tif"))
otb_root <- path.expand(Sys.getenv("OTB_ROOT"))  # Ordner, der bin/ enthält.
gili <- if (nzchar(otb_root)) {
  linkOTB(bin_OTB = file.path(otb_root, "bin"), root_OTB = otb_root)
} else {
  linkOTB()
}
if (!isTRUE(gili$exist)) {
  stop("OTB wurde nicht gefunden. OTB installieren und OTB_ROOT auf den ",
       "Installationsordner setzen; siehe den Aufklappabschnitt zur OTB-Installation.")
}
cmd <- parseOTBFunction(algo = "BandMathX", gili = gili)
cmd$help <- NULL
# Pfade und Klammern des Ausdrucks als einzelne Kommandoargumente übergeben.
cmd$il <- shQuote(normalizePath("output/otb/eingabe.tif"))
cmd$out <- c(shQuote(file.path(normalizePath("output/otb"), "standardisiert.tif")), "float")
cmd$exp <- shQuote(readLines("output/otb/ausdruck.txt"))
status <- runOTB(cmd, gili = gili)
if (is.numeric(status) && length(status) == 1 && status != 0) {
  stop("BandMathX ist fehlgeschlagen (Status ", status, "). OTB-Ausgabe prüfen.")
}
referenz <- rast("output/otb/referenz_r.tif")
ergebnis <- rast("output/otb/standardisiert.tif")
stopifnot(compareGeom(referenz, ergebnis))
write.csv(data.frame(band = names(referenz),
                      max_abs_differenz = global(abs(referenz - ergebnis), "max", na.rm = TRUE)[, 1]),
          "output/otb/vergleich.csv", row.names = FALSE)
