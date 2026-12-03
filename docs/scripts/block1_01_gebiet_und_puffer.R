# ------------------------------------------------------------
# Titel:   Burgwald – Gebietsgrenze puffern
# Autor:   Ihr Name
# Datum:   JJJJ-MM-TT
# Zweck:   Gebietsgrenze laden, puffern und Ergebnisse speichern
# Quelle:  https://github.com/gisma/LV-19-d19-006-25-R
# Eingabe: data/burgwald_hull.GPKG
# Ausgabe: Puffer als GeoPackage und Karte unter output/
# Start:   RStudio-Projekt burgwald-mini.Rproj öffnen
# ------------------------------------------------------------

# 1. Paket ---------------------------------------------------
library(sf)

# 2. Einstellungen -------------------------------------------
puffer_m <- 100

daten_url <- paste0(
  "https://raw.githubusercontent.com/",
  "gisma/LV-19-d19-006-25-R/main/burgwald_hull.GPKG"
)
eingabe <- file.path("data", "burgwald_hull.GPKG")
ausgabe <- file.path("output", paste0("puffer_", puffer_m, "m"))

# 3. Daten laden ---------------------------------------------
# Der Download erfolgt nur, wenn die Eingabedatei noch fehlt.
if (!file.exists(eingabe)) {
  download.file(daten_url, destfile = eingabe, mode = "wb")
}
gebiet <- st_read(eingabe, quiet = TRUE)

# 4. Verarbeiten ---------------------------------------------
# UTM 32N verwendet Meter: Der Pufferabstand ist damit eindeutig.
gebiet <- st_transform(gebiet, 25832)
puffer <- st_buffer(gebiet, dist = puffer_m)

# 5. Ergebnisse speichern ------------------------------------
# Nur die gleichnamige Ergebnisdatei wird beim Wiederholen ersetzt.
st_write(puffer, paste0(ausgabe, ".gpkg"),
         delete_dsn = TRUE, quiet = TRUE)

png(paste0(ausgabe, ".png"), width = 1000, height = 800)
plot(st_geometry(puffer), col = "lightblue",
     main = paste("Burgwald – Puffer", puffer_m, "m"))
plot(st_geometry(gebiet), col = "darkgreen", add = TRUE)
legend("topright", legend = c("Gebiet", "Puffer"),
       fill = c("darkgreen", "lightblue"), bty = "n")
dev.off()

# 6. Kontrollieren -------------------------------------------
print(st_crs(gebiet)$epsg)
print(data.frame(
  gebiet_km2 = as.numeric(st_area(gebiet)) / 1e6,
  puffer_km2 = as.numeric(st_area(puffer)) / 1e6
))
print(list.files("output"))
