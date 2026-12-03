# Regression: STAC scaling exactly once, integer SCL and common validity.
library(terra)
repo <- normalizePath('.')
code <- parse('scripts/block1_03_sentinel_earth_search.R')
for (expr in code) {
  if (is.call(expr) && identical(expr[[1]], as.name('<-')) &&
      identical(expr[[2]], as.name('auf_earthsearch_gitter'))) eval(expr)
}
tmp <- tempfile('earthsearch-test-', tmpdir = '/tmp')
dir.create(tmp)
r <- rast(nrows = 12, ncols = 12, xmin = 483900, xmax = 484020,
          ymin = 5642400, ymax = 5642520, crs = 'EPSG:32632', vals = 1000)
items <- list(id = 'test', properties = list('earthsearch:boa_offset_applied' = TRUE), assets = list())
for (key in c('blue', 'green', 'red', 'nir', 'scl')) {
  a <- r
  values(a) <- 0.1
  if (key == 'nir') values(a) <- 0.5
  if (key == 'scl') a <- rast(nrows = 6, ncols = 6, extent = ext(r), crs = crs(r), vals = 4)
  path <- file.path(tmp, paste0(key, '.tif'))
  # Include TIFF scale/offset metadata to catch accidental double scaling.
  writeRaster(a, path, datatype = 'INT2U', scale = if (key == 'scl') 1 else 0.0001,
              offset = 0, overwrite = TRUE)
  items$assets[[key]] <- list(href = path, 'raster:bands' = list(list(
    nodata = 0, scale = 0.0001, offset = -0.1)))
}
# The raw TIFF values above are stored with scale. Compare expected values
# against raw values read after explicitly resetting the TIFF metadata.
raw <- rast(items$assets$red$href)
scoff(raw) <- matrix(c(1, 0), nrow = 1)
expected <- values(raw, mat = FALSE)[1] * 0.0001
x <- auf_earthsearch_gitter(items, r)
stopifnot(compareGeom(x[[1]], r), nlyr(x) == 6,
          all(abs(values(x[[3]]) - expected) < 1e-8),
          all(values(x[[5]]) == 4), all(values(x[[6]]) == 1))
items$properties[['earthsearch:boa_offset_applied']] <- FALSE
y <- auf_earthsearch_gitter(items, r)
stopifnot(all(abs(values(y[[3]]) - (expected - 0.1)) < 1e-8))
items$properties[['earthsearch:boa_offset_applied']] <- NULL
stopifnot(inherits(try(auf_earthsearch_gitter(items, r), silent = TRUE), 'try-error'))
cat('PASS: Earth Search scaling, BOA offset metadata, SCL and output grid\n')
