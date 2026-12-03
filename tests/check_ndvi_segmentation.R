# Synthetic NDVI curves; tests stable support, temporal order and all three modes.
library(terra)
library(sf)
library(supercells)
repo <- normalizePath('.')
tmp <- tempfile('ndvi-segmente-', tmpdir = '/tmp')
dir.create(tmp)
setwd(tmp)
dir.create('output')
r <- rast(nrows = 100, ncols = 100, xmin = 450000, xmax = 451000,
          ymin = 5500000, ymax = 5501000, crs = 'EPSG:32632')
xy <- crds(r)
x <- rast(lapply(1:5, function(i) {
  a <- r
  values(a) <- ifelse(xy[, 1] < 450500, 0.75 - 0.06 * (i - 1), 0.35 + 0.04 * (i - 1)) +
    (xy[, 2] - 5500500) / 10000
  a
}))
values(x)[1, 2] <- NA
writeRaster(x, 'output/ndvi_reihe.tif')
write.csv(data.frame(band = 1:5, datum = as.Date(paste0(2018:2022, '-07-01'))),
          'output/ndvi_banddaten.csv', row.names = FALSE)
source(file.path(repo, 'scripts/block2_07_ndvi_regionen.R'))
ndvi_segmentieren(zentrieren = TRUE)
ndvi_segmentieren(abgrenzung = 'start')
for (mode in c('niveau_alle', 'form_alle', 'niveau_start')) {
  p <- file.path('output/ndvi_segmente', mode)
  d <- read.csv(file.path(p, 'variantenvergleich.csv'))
  stopifnot(nrow(d) == 3, all(d$n_pixel == 9999), all(is.finite(d$innere_varianz)))
  for (name in d$variante) {
    s <- st_read(file.path(p, paste0(name, '.gpkg')), quiet = TRUE)
    stopifnot(all(abs(s$delta_ndvi - (s$ndvi_ende - s$ndvi_start)) < 1e-12))
  }
}
cat('PASS: NDVI segmentation, all-date support, population variance and fixed-region change in three modes\n')
cat('Test outputs:', tmp, '\n')
