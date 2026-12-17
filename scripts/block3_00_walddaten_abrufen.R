# Sitzung 7/8: vergleichbare L2A-Eingaben für Universitätswald und Burgwald.
# Im Projekt waldklassifikation.Rproj ausführen. Die fertigen Eingaben liegen
# im Downloadpaket; ein neuer Abruf benötigt CDSE_ID und CDSE_SECRET.
library(terra)
library(sf)
library(CDSE)

datum_uniwald <- as.Date("2017-05-10")
datum_burgwald <- as.Date(read.csv("data/auswahl_burgwald.csv")$datum[1])
scl_behalten <- c(4, 5, 6, 7)
baender <- c("B02", "B03", "B04", "B05", "B06", "B07", "B08", "B11", "B12")
original <- rast("data/sentinel_uniwald.grd")
burgwald <- st_read("data/aoi_burgwald.gpkg", quiet = TRUE) |> st_transform(32632)
bb <- st_bbox(burgwald)
burgwald_gitter <- rast(xmin = floor(bb["xmin"] / 10) * 10,
                        xmax = ceiling(bb["xmax"] / 10) * 10,
                        ymin = floor(bb["ymin"] / 10) * 10,
                        ymax = ceiling(bb["ymax"] / 10) * 10,
                        resolution = 10, crs = "EPSG:32632")
gebiete <- list(uniwald = st_as_sf(as.polygons(ext(original), crs = crs(original))),
               burgwald = burgwald)
gitter <- list(uniwald = original[[1]], burgwald = burgwald_gitter)
termine <- c(uniwald = as.character(datum_uniwald), burgwald = as.character(datum_burgwald))
evalscript <- '//VERSION=3
function setup() {
  return {
    input: [{bands: ["B02","B03","B04","B05","B06","B07","B08","B11","B12","SCL","dataMask"],
             units: ["REFLECTANCE","REFLECTANCE","REFLECTANCE","REFLECTANCE","REFLECTANCE","REFLECTANCE","REFLECTANCE","REFLECTANCE","REFLECTANCE","DN","DN"]}],
    output: {bands: 11, sampleType: "FLOAT32"}
  };
}
function evaluatePixel(s) {
  return [s.B02,s.B03,s.B04,s.B05,s.B06,s.B07,s.B08,s.B11,s.B12,s.SCL,s.dataMask];
}'
client <- NULL
bezug <- list()
for (gebiet in names(gebiete)) {
  vorlage <- gitter[[gebiet]]
  flaeche <- gebiete[[gebiet]]
  datei <- paste0("data/", gebiet, "_praediktoren.tif")
  qualitaet_datei <- paste0("data/", gebiet, "_qualitaet.tif")
  manifest_datei <- paste0(datei, ".rds")
  anfrage <- list(gebiet = st_as_binary(st_geometry(flaeche)), datum = termine[[gebiet]],
                  gitter = as.vector(ext(vorlage)), aufloesung = res(vorlage),
                  crs = crs(vorlage), kollektion = "sentinel-2-l2a",
                  einheit = "REFLECTANCE", evalscript = evalscript,
                  scl_behalten = scl_behalten, mosaicking = "leastCC")
  if (file.exists(datei)) {
    if (!file.exists(manifest_datei) || !file.exists(qualitaet_datei) ||
        !identical(readRDS(manifest_datei)$anfrage, anfrage) ||
        !compareGeom(rast(datei)[[1]], vorlage, stopOnError = FALSE)) {
      stop("Vorhandene Eingaben passen nicht zum Abruf: ", datei,
           ". Für geänderte Termine oder Gebiete eine Projektkopie verwenden.")
    }
  } else {
    if (is.null(client)) {
      id <- Sys.getenv("CDSE_ID"); secret <- Sys.getenv("CDSE_SECRET")
      if (!nzchar(id) || !nzchar(secret)) stop("CDSE_ID / CDSE_SECRET fehlen.")
      client <- CDSE::GetOAuthClient(id = id, secret = secret)
    }
    rahmen <- st_as_sf(as.polygons(ext(vorlage), crs = crs(vorlage)))
    bbox <- as.numeric(st_bbox(st_transform(rahmen, 4326)))
    message("L2A-Abruf: ", gebiet, " · ", termine[[gebiet]])
    roh <- CDSE::GetImage(bbox = bbox, time_range = termine[[gebiet]],
                          collection = "sentinel-2-l2a", script = evalscript,
                          resolution = 10, format = "image/tiff",
                          mosaicking_order = "leastCC", client = client)
    stopifnot(nlyr(roh) == 11)
    x <- c(project(roh[[1:9]], vorlage, method = "bilinear"),
           project(roh[[10:11]], vorlage, method = "near"))
    names(x) <- c(baender, "SCL", "dataMask")
    stopifnot(all(na.omit(values(x[["SCL"]], mat = FALSE)) %in% 0:11),
              all(na.omit(values(x[["dataMask"]], mat = FALSE)) %in% 0:1))
    innen <- rasterize(vect(flaeche), vorlage, field = 1, background = NA)
    gueltig <- x[["SCL"]] %in% scl_behalten & x[["dataMask"]] == 1 &
      sum(!is.na(x[[baender]])) == length(baender) & (x[["B08"]] + x[["B04"]]) > 0
    spektral <- mask(mask(x[[baender]], gueltig, maskvalues = 0), innen)
    ndvi <- (spektral[["B08"]] - spektral[["B04"]]) /
      (spektral[["B08"]] + spektral[["B04"]])
    names(ndvi) <- "NDVI"
    praediktoren <- c(spektral, ndvi)
    if (global(!is.na(ndvi), "sum", na.rm = TRUE)[1, 1] == 0) {
      stop("Keine gültigen Pixel für ", gebiet, "; Termin und SCL prüfen.")
    }
    writeRaster(praediktoren, datei, overwrite = FALSE)
    writeRaster(mask(x[[c("SCL", "dataMask")]], innen), qualitaet_datei, overwrite = TRUE)
    saveRDS(list(anfrage = anfrage, abgerufen = Sys.time(),
                 CDSE = as.character(packageVersion("CDSE"))), manifest_datei)
  }
  bezug[[gebiet]] <- data.frame(gebiet = gebiet, datum = termine[[gebiet]],
                                datei = datei, produkt = "Sentinel-2 L2A",
                                spektrale_einheit = "Reflexion (0–1, Ausreißer möglich)",
                                rasterweite_m = 10,
                                md5 = unname(tools::md5sum(datei)))
}
write.csv(do.call(rbind, bezug), "data/waldaufnahmen.csv", row.names = FALSE)
print(do.call(rbind, bezug))
