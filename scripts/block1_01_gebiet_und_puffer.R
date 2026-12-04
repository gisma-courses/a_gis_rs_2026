# Block 1 · Sitzung 1 · Untersuchungsgebiet prüfen und puffern
# Start: RStudio-Projekt öffnen; Arbeitsverzeichnis ist der Projektordner.
# Eingabe: gültige Kurs-AOI in data/aoi.gpkg (EPSG:32632).
# Ergebnisse: GeoPackage, Karte und Flächentabelle je Pufferabstand.
library(sf)

# 1. Einstellungen
puffer_m <- 100
eingabe <- file.path("data", "aoi.gpkg")
dir.create("output", showWarnings = FALSE)
ausgabe <- file.path("output", paste0("puffer_", puffer_m, "m"))

# 2. Eingabe und räumlichen Bezug prüfen
if (!file.exists(eingabe)) stop("data/aoi.gpkg fehlt. Projektordner und Arbeitsverzeichnis prüfen.")
gebiet <- st_read(eingabe, quiet = TRUE)
if (is.na(st_crs(gebiet))) stop("Der Eingabe fehlt ein Koordinatensystem.")
if (!all(st_geometry_type(gebiet) %in% c("POLYGON", "MULTIPOLYGON"))) {
  stop("Als Untersuchungsgebiet werden Flächen benötigt.")
}
if (any(st_is_empty(gebiet)) || !all(st_is_valid(gebiet))) {
  stop("Die Eingabe enthält leere oder ungültige Geometrien. Datenherkunft und Geometrie prüfen.")
}
gebiet <- st_transform(gebiet, 32632)
if (any(as.numeric(st_area(gebiet)) <= 0)) stop("Die Eingabe enthält Flächen ohne positiven Flächeninhalt.")
stopifnot(length(puffer_m) == 1, is.finite(puffer_m), puffer_m > 0)

# 3. Im metrischen Koordinatensystem puffern
puffer <- st_buffer(gebiet, dist = puffer_m)
stopifnot(all(st_is_valid(puffer)), all(lengths(st_covered_by(gebiet, puffer)) > 0))

# 4. Ergebnisse getrennt von den Eingangsdaten speichern
st_write(puffer, paste0(ausgabe, ".gpkg"), delete_dsn = TRUE, quiet = TRUE)
kennwerte <- data.frame(
  puffer_m = puffer_m,
  gebiet_km2 = as.numeric(st_area(st_union(gebiet))) / 1e6,
  puffer_km2 = as.numeric(st_area(st_union(puffer))) / 1e6
)
kennwerte$zusaetzlich_km2 <- kennwerte$puffer_km2 - kennwerte$gebiet_km2
write.csv(kennwerte, paste0(ausgabe, "_flaechen.csv"), row.names = FALSE)
png(paste0(ausgabe, ".png"), width = 1200, height = 1000, res = 150)
par(mar = c(3, 3, 3, 1))
plot(st_geometry(puffer), col = "#D6EAF8", border = "#0077BB",
     main = paste("Untersuchungsgebiet mit", puffer_m, "m Puffer"), axes = TRUE)
plot(st_geometry(gebiet), col = "#228833", border = "#12551D", add = TRUE)
legend("bottomleft", c("Untersuchungsgebiet", "Gepuffertes Gebiet"),
       fill = c("#228833", "#D6EAF8"), bty = "n", cex = 0.8)
dev.off()

# 5. Tatsächlich erzeugte Ergebnisse kontrollieren
print(st_crs(gebiet)$epsg)
print(kennwerte)
print(list.files("output", pattern = paste0("puffer_", puffer_m, "m")))
