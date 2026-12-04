library(sf)
root <- getwd()
script <- readLines("entwuerfe/sitzung01/scripts/block1_01_gebiet_und_puffer.R", encoding = "UTF-8")
z <- tempfile("sitzung01-"); dir.create(z); dir.create(file.path(z, "data"))
file.copy("data/block1_beispiel/aoi.gpkg", file.path(z, "data/aoi.gpkg"))
pruefen <- function() {
  setwd(z); on.exit(setwd(root))
  for (abstand in c(100, 500)) {
    code <- sub("puffer_m <- 100", paste("puffer_m <-", abstand), script, fixed = TRUE)
    eval(parse(text = code), envir = new.env(parent = globalenv()))
    tab <- read.csv(paste0("output/puffer_", abstand, "m_flaechen.csv"))
    stopifnot(abs(tab$gebiet_km2 - 16.302175) < 1e-4,
              abs(tab$puffer_km2 - c(`100` = 17.955309, `500` = 25.195875)[as.character(abstand)]) < 1e-4)
    p <- st_read(paste0("output/puffer_", abstand, "m.gpkg"), quiet = TRUE)
    stopifnot(all(st_is_valid(p)), st_crs(p)$epsg == 32632)
  }
  # Der frühere Datensatz muss vor jeder Pufferberechnung abgewiesen werden.
  file.copy(file.path(root, "data/block1_beispiel/burgwald_hull.GPKG"), "data/aoi.gpkg", overwrite = TRUE)
  e <- tryCatch(eval(parse(text = script), envir = new.env(parent = globalenv())), error = identity)
  stopifnot(inherits(e, "error"), grepl("ungültige Geometrien", conditionMessage(e), fixed = TRUE))
}
pruefen()
cat("PASS: valid AOI, measured areas for 100/500 m and rejection of the invalid legacy geometry\n")
