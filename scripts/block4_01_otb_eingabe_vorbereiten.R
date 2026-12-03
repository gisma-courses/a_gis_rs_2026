# WS11: vollständig gültigen Ausschnitt vorbereiten und in R standardisieren.
library(terra)
dir.create("output/otb", recursive = TRUE, showWarnings = FALSE)
datum <- as.Date(read.csv("data/auswahl.csv")$datum[1])
x <- rast(file.path("data/sentinel", paste0("s2_", datum, ".tif")))
behalten <- read.csv("data/qualitaetsmaske.csv")$scl
gueltig <- x[[5]] %in% behalten & x[[6]] == 1 & sum(!is.na(x[[1:4]])) == 4
m <- as.matrix(gueltig, wide = TRUE)
start <- NULL; seite <- 20L
for (r in seq.int(1L, nrow(m) - seite + 1L, by = seite)) {
  for (c in seq.int(1L, ncol(m) - seite + 1L, by = seite)) {
    teil <- m[r:(r + seite - 1L), c:(c + seite - 1L)]
    if (all(!is.na(teil) & teil == 1)) {
      start <- c(r, c); break
    }
  }
  if (!is.null(start)) break
}
if (is.null(start)) stop("Kein vollständig gültiges 20×20-Zellen-Fenster vorhanden.")
west <- xmin(x) + (start[2] - 1) * res(x)[1]
nord <- ymax(x) - (start[1] - 1) * res(x)[2]
x <- crop(x[[1:4]], ext(west, west + seite * res(x)[1], nord - seite * res(x)[2], nord))
stopifnot(all(is.finite(values(x))))
mu <- global(x, "mean")[, 1]; s <- global(x, "sd")[, 1]
stopifnot(all(is.finite(s) & s > 0))
writeRaster(x, "output/otb/eingabe.tif", overwrite = TRUE)
writeRaster((x - mu) / s, "output/otb/referenz_r.tif", overwrite = TRUE)
write.csv(data.frame(band = names(x), mittelwert = mu, standardabweichung = s, datum = datum),
          "output/otb/bandstatistiken.csv", row.names = FALSE)
zahl <- function(v) format(v, digits = 17, scientific = TRUE, trim = TRUE, decimal.mark = ".")
terme <- paste0("(im1b", seq_len(nlyr(x)), "-", zahl(mu), ")/", zahl(s))
writeLines(paste0("{", paste(terme, collapse = ","), "}"), "output/otb/ausdruck.txt")
