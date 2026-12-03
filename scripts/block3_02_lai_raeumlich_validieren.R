# WS08: gleiche Prädiktoren und RF-Einstellungen, zufällige bzw. räumliche CV.
library(terra)
library(sf)
library(caret)
library(CAST)
source("scripts/block3_hilfsfunktionen.R")
z <- "output/lai"
d <- readRDS(file.path(z, "training.rds"))
f <- st_read(file.path(z, "referenzen_vollstaendig.gpkg"), quiet = TRUE)
x <- lai_praediktoren()
variablen <- read.csv(file.path(z, "praediktoren.csv"))$praediktor
set.seed(42)
zufall_test <- createFolds(d$LAI, k = 3, returnTrain = FALSE)
zufall <- list(test = zufall_test, train = lapply(zufall_test, function(i) setdiff(seq_len(nrow(d)), i)))
set.seed(42)
raum_folds <- knndm(f, x, k = 3)
raum <- list(train = raum_folds$indx_train, test = raum_folds$indx_test)
saveRDS(list(zufall = zufall, raum = raum), file.path(z, "faltungen.rds"))
ergebnisse <- list()
for (typ in c("zufall", "raum")) {
  falten <- if (typ == "zufall") zufall else raum
  stopifnot(identical(sort(as.integer(unlist(falten$test))), seq_len(nrow(d))))
  modell <- lai_rf(d, variablen, falten)
  saveRDS(modell, file.path(z, paste0("rf_", typ, ".rds")))
  write.csv(modell$pred, file.path(z, paste0("cv_vorhersagen_", typ, ".csv")), row.names = FALSE)
  ergebnisse[[typ]] <- data.frame(pruefung = typ, lai_fehler(modell))
  karte <- f; karte$faltung <- NA_integer_
  for (j in seq_along(falten$test)) karte$faltung[falten$test[[j]]] <- j
  st_write(karte, file.path(z, paste0("faltungen_", typ, ".gpkg")), delete_dsn = TRUE, quiet = TRUE)
  gd <- geodist(f, x, CVtest = falten$test, CVtrain = falten$train)
  saveRDS(gd, file.path(z, paste0("geodist_", typ, ".rds")))
  png(file.path(z, paste0("geodist_", typ, ".png")), width = 1100, height = 800)
  plot(gd); dev.off()
}
write.csv(do.call(rbind, ergebnisse), file.path(z, "cv_fehler.csv"), row.names = FALSE)
