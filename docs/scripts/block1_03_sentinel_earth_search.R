# Sentinel-2: Earth Search / Element 84, öffentlicher STAC-Katalog und COGs.
# Im RStudio-Projekt aus Sitzung 1 ausführen. Nach dem Einzelabruf Inf wählen.
# Folgeauswertung: block1_04_ndvi_berechnen.R, Bandfolge B02, B03, B04, B08, SCL, dataMask.
library(sf)
library(terra)
library(rstac)
library(dplyr)

# 1. Einstellungen -----------------------------------------------------
jahre <- 2018:2022
monate <- 6:8
anzahl_abrufe <- 1
aoi_datei <- "data/aoi.gpkg"
ordner <- "data/sentinel"
katalog <- "https://earth-search.aws.element84.com/v1/"
kollektion <- "sentinel-2-l2a"
dir.create(ordner, recursive = TRUE, showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)

# 2. Gemeinsames Gitter, entsprechend dem CDSE-Weg ----------------------
aoi <- st_read(aoi_datei, quiet = TRUE) |> st_transform(32632)
stopifnot(nrow(aoi) == 1, all(st_is_valid(aoi)))
bb <- st_bbox(aoi)
if (max(bb["xmax"] - bb["xmin"], bb["ymax"] - bb["ymin"]) > 5000) {
  stop("Für den Abruf aus Block 1 höchstens 5 km Kantenlänge wählen.")
}
vorlage <- rast(xmin = floor(bb["xmin"] / 10) * 10,
                xmax = ceiling(bb["xmax"] / 10) * 10,
                ymin = floor(bb["ymin"] / 10) * 10,
                ymax = ceiling(bb["ymax"] / 10) * 10,
                resolution = 10, crs = "EPSG:32632")
bbox_wgs84 <- as.numeric(st_bbox(st_transform(aoi, 4326)))

# 3. Suche und Tagesauswahl --------------------------------------------
zeitraum <- paste0(min(jahre), "-01-01T00:00:00Z/", max(jahre), "-12-31T23:59:59Z")
treffer <- stac(katalog) |>
  stac_search(collections = kollektion, bbox = bbox_wgs84,
              # Kleine Seiten vermeiden zu große Serverantworten.
              # items_fetch() lädt sämtliche Folgeseiten der Suche.
              datetime = zeitraum, limit = 100) |>
  post_request() |>
  items_fetch()
saveRDS(treffer, "data/stac_treffer_earthsearch.rds")
if (!length(treffer$features)) stop("Earth Search liefert für diese Suche keine Szenen.")
tabelle <- data.frame(
  item_id = vapply(treffer$features, function(i) i$id, character(1)),
  datum = as.Date(vapply(treffer$features, function(i) i$properties$datetime, character(1))),
  wolken = vapply(treffer$features, function(i) {
    w <- i$properties[["eo:cloud_cover"]]
    if (is.null(w)) NA_real_ else as.numeric(w)
  }, numeric(1))
)
tabelle$jahr <- as.integer(format(tabelle$datum, "%Y"))
tabelle$monat <- as.integer(format(tabelle$datum, "%m"))
kandidaten <- tabelle |>
  filter(jahr %in% jahre, monat %in% monate) |>
  group_by(jahr, datum) |>
  summarise(szenen = n(), wolken_mittel = mean(wolken, na.rm = TRUE), .groups = "drop") |>
  filter(is.finite(wolken_mittel)) |>
  arrange(jahr, wolken_mittel, datum)
write.csv(kandidaten, "output/aufnahmekandidaten_earthsearch.csv", row.names = FALSE)
vorschlag <- kandidaten |> group_by(jahr) |> slice_head(n = 1) |> ungroup()
if (nrow(vorschlag) != length(jahre)) stop("Für mindestens ein Jahr fehlen Kandidaten.")
if (!file.exists("data/auswahl.csv")) write.csv(vorschlag, "data/auswahl.csv", row.names = FALSE)
print(kandidaten)

# 4. Pro Szene die fünf benötigten Bänder lesen -------------------------
# Terra kann TIFF-Skalierungsangaben automatisch anwenden. Wir setzen sie
# explizit zurück und verwenden genau einmal die dokumentierten STAC-Werte.
auf_earthsearch_gitter <- function(item, vorlage) {
  alte_konfiguration <- getGDALconfig("GDAL_DISABLE_READDIR_ON_OPEN")
  setGDALconfig("GDAL_DISABLE_READDIR_ON_OPEN", "EMPTY_DIR")
  on.exit(setGDALconfig("GDAL_DISABLE_READDIR_ON_OPEN", alte_konfiguration), add = TRUE)
  schluessel <- c("blue", "green", "red", "nir", "scl")
  bandnamen <- c("B02", "B03", "B04", "B08", "SCL")
  angewandt <- item$properties[["earthsearch:boa_offset_applied"]]
  if (!is.logical(angewandt) || length(angewandt) != 1 || is.na(angewandt)) {
    stop("BOA-Offset-Behandlung fehlt in den Metadaten: ", item$id)
  }
  baender <- lapply(schluessel, function(key) {
    asset <- item$assets[[key]]
    info <- asset[["raster:bands"]][[1]]
    if (is.null(asset$href) || is.null(info)) stop("Bandmetadaten fehlen: ", item$id, " / ", key)
    adresse <- if (grepl("^https?://", asset$href)) paste0("/vsicurl/", asset$href) else asset$href
    roh <- rast(adresse)
    stopifnot(nlyr(roh) == 1)
    scoff(roh) <- matrix(c(1, 0), nrow = 1)
    # Das Quellfenster mit Rand lesen, damit bilineare Interpolation möglich ist.
    rahmen <- project(as.polygons(ext(vorlage), crs = crs(vorlage)), crs(roh))
    bereich <- ext(rahmen) + max(res(roh)) * 2
    roh <- crop(roh, bereich, snap = "out")
    if (!is.null(info$nodata)) roh <- ifel(roh == info$nodata, NA, roh)
    if (key != "scl") {
      if (is.null(info$scale) || is.null(info$offset)) stop("Skalierung fehlt: ", item$id)
      offset <- if (angewandt) 0 else info$offset
      roh <- roh * info$scale + offset
    }
    project(roh, vorlage, method = if (key == "scl") "near" else "bilinear")
  })
  bild <- rast(baender)
  names(bild) <- bandnamen
  scl <- values(bild[["SCL"]], mat = FALSE)
  if (any(!is.na(scl) & !scl %in% 0:11)) stop("Ungültige SCL in Szene ", item$id)
  vorhanden <- sum(!is.na(bild)) == 5 & bild[["SCL"]] > 0
  # Alle Bänder aus derselben Szene übernehmen, auch bei späterer Mosaikbildung.
  bild <- mask(bild, vorhanden, maskvalues = 0)
  bild <- c(bild, ifel(vorhanden, 1, NA))
  names(bild)[6] <- "dataMask"
  bild
}

# 5. Ausgewählte Tage lesen, Gitter prüfen und Herkunft speichern --------
# Auswahl bei jeder Wiederholung neu einlesen.
auswahl <- read.csv("data/auswahl.csv")
auswahl$datum <- as.Date(auswahl$datum)
auswahl <- auswahl[order(auswahl$datum), , drop = FALSE]
stopifnot(nrow(auswahl) == length(jahre), !anyNA(auswahl$datum),
          !anyDuplicated(auswahl$datum),
          setequal(as.integer(format(auswahl$datum, "%Y")), jahre),
          all(auswahl$datum %in% kandidaten$datum))
for (i in seq_len(min(nrow(auswahl), anzahl_abrufe))) {
  tag <- as.character(auswahl$datum[i])
  index <- which(tabelle$datum == tag & is.finite(tabelle$wolken))
  index <- index[order(tabelle$wolken[index], tabelle$item_id[index])]
  items <- treffer$features[index]
  datei <- file.path(ordner, paste0("s2_", tag, ".tif"))
  manifest_datei <- paste0(datei, ".rds")
  anfrage <- list(quelle = "Earth Search / Element 84", katalog = katalog,
    kollektion = kollektion, datum = tag, aoi = st_as_binary(st_geometry(aoi)),
    gitter = as.vector(ext(vorlage)), crs = crs(vorlage), aufloesung = res(vorlage),
    items = items, verfahren = "STAC-Skalierung; bilinear/near; cover-v1")
  if (file.exists(datei)) {
    if (!file.exists(manifest_datei) || !identical(readRDS(manifest_datei)$anfrage, anfrage) ||
        !compareGeom(rast(datei)[[1]], vorlage, stopOnError = FALSE)) {
      stop("Vorhandener Abruf passt nicht zu Earth Search/Gebiet/Einstellungen: ", datei,
           ". Für einen neuen Abruf data/sentinel in einer Projektkopie archivieren.")
    }
    next
  }
  bild <- auf_earthsearch_gitter(items[[1]], vorlage)
  for (j in seq_along(items)[-1]) bild <- cover(bild, auf_earthsearch_gitter(items[[j]], vorlage))
  bild[[6]] <- ifel(is.na(bild[[6]]), 0, 1)
  stopifnot(compareGeom(bild[[1]], vorlage))
  zwischenstand <- tempfile("earthsearch-", tmpdir = ordner, fileext = ".tif")
  writeRaster(bild, zwischenstand, datatype = "FLT4S")
  if (file.info(zwischenstand)$size >= 100 * 1024^2) {
    unlink(zwischenstand)
    stop("Ausgabedatei erreicht die GitHub-Grenze. Gebiet in kleinere Kacheln teilen.")
  }
  saveRDS(list(anfrage = anfrage, abgerufen = Sys.time(),
               terra = as.character(packageVersion("terra"))), paste0(zwischenstand, ".rds"))
  stopifnot(file.rename(zwischenstand, datei),
            file.rename(paste0(zwischenstand, ".rds"), manifest_datei))
  message("Gespeichert: ", datei)
}
writeLines(capture.output(sessionInfo()), "output/sessionInfo_earthsearch.txt")
