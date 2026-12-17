# Check the actual downloaded teaching project; no network access required.
library(terra)
library(landscapemetrics)
repo <- normalizePath('.')
tmp <- tempfile('landscape-2024-', tmpdir = '/tmp')
dir.create(tmp)
unzip('assets/landscape_metrics_2024_original.zip', exdir = tmp)
setwd(file.path(tmp, 'eon2024-exercises-main'))
stopifnot(file.exists('eon2024-exercises.Rproj'))
source(file.path(repo, 'scripts/block2_zusatz_landscape_metrics_2024.R'))
t <- read.csv('output/muster/kennwerte.csv')
stopifnot(nrow(t) == 8, all(c('r1', 'r9', 'lc_small2') %in% t$variante))
a <- t[t$variante == 'original', ]
b <- t[t$variante == 'umgeordnet', ]
stopifnot(abs(a$shdi - b$shdi) < 1e-12,
          abs(a$h_zellen_bits - b$h_zellen_bits) < 1e-12,
          b$te_m > a$te_m, b$ai < a$ai)
f <- read.csv('output/muster/klassenanteile.csv')
stopifnot(identical(f$count[f$variante == 'original'], f$count[f$variante == 'umgeordnet']))
# For projected, equal-area raster cells ED must equal TE / valid area in hectares.
ha <- a$n_pixel * prod(res(x)) / 10000
stopifnot(abs(a$ed_m_pro_ha - a$te_m / ha) < 1e-8)
# Die zweite Originallösung muss sf selbst laden, ohne vorher solutions1.R.
source('solutions2.R')
stopifnot(inherits(my_polygons, 'sf'),
          all(c('ent', 'relmutinf', 'ai', 'shdi') %in% names(my_polygons)))
cat('PASS: Original ZIP/Rproj, real examples, eight variants, shuffle invariants and edge-density units\n')
cat('Test outputs:', tmp, '\n')
