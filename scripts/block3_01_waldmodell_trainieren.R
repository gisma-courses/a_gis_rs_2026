# Sitzung 7: Klassifikation und Güteprüfung sind ein gemeinsamer Arbeitsschritt.
library(terra)
library(sf)
library(caret)
library(randomForest)
source("scripts/block3_wald_hilfsfunktionen.R")

z <- "output/waldmodell"
dir.create(z, recursive = TRUE, showWarnings = FALSE)
x <- wald_eingabe("uniwald")
f <- st_read("data/trainingsites_LUC.gpkg", quiet = TRUE) |> st_transform(crs(x))
f$poly_id <- seq_len(nrow(f))
write.csv(data.frame(poly_id = f$poly_id, klasse = f$Type,
                      geometriepruefung = st_is_valid(f, reason = TRUE)),
          file.path(z, "referenzgeometrien.csv"), row.names = FALSE)
f <- st_make_valid(f)
f <- f[!st_is_empty(f), ]
stopifnot(all(st_is_valid(f)), !anyNA(f$Type), !anyDuplicated(f$poly_id))
klassen <- sort(unique(as.character(f$Type)))

# Eindeutige Rasterzellen verwenden; überlappende Referenzpolygone ausschließen.
alle <- extract(x, vect(f), cells = TRUE)
doppelt <- duplicated(alle$cell) | duplicated(alle$cell, fromLast = TRUE)
alle <- alle[!doppelt & rowSums(is.finite(as.matrix(alle[, wald_variablen]))) == length(wald_variablen), ]
set.seed(42)
indices <- unlist(lapply(split(seq_len(nrow(alle)), alle$ID), function(i) {
  i[sample.int(length(i), min(5L, length(i)))]
}), use.names = FALSE)
d <- alle[indices, , drop = FALSE]
d$poly_id <- f$poly_id[d$ID]
d$Type <- factor(f$Type[d$ID], levels = klassen)
d <- d[order(d$poly_id, d$cell), ]
rownames(d) <- NULL
xy <- xyFromCell(x, d$cell)
d$x <- xy[, 1]; d$y <- xy[, 2]
stopifnot(!anyDuplicated(d$cell), all(table(d$Type) > 0))
polygone <- unique(d[, c("poly_id", "Type")])
if (any(table(polygone$Type) < 3)) {
  stop("Für drei polygonweise Testteile sind mindestens drei gültige Polygone je Klasse nötig.")
}
stichprobe <- merge(as.data.frame(table(d$Type)),
                    as.data.frame(table(polygone$Type)), by = "Var1")
names(stichprobe) <- c("klasse", "punkte", "polygone")
write.csv(stichprobe, file.path(z, "stichprobe.csv"), row.names = FALSE)
abdeckung <- data.frame(poly_id = f$poly_id, klasse = f$Type,
                        geeignete_zellen = tabulate(alle$ID, nbins = nrow(f)),
                        stichprobenpunkte = tabulate(d$ID, nbins = nrow(f)))
write.csv(abdeckung, file.path(z, "referenzabdeckung.csv"), row.names = FALSE)
punkte <- st_as_sf(d, coords = c("x", "y"), crs = crs(x), remove = FALSE)
st_write(punkte, file.path(z, "stichprobenpunkte.gpkg"), delete_dsn = TRUE, quiet = TRUE)

# Zufällige Punktfaltungen und ganze, nach Klasse verteilte Referenzpolygone.
set.seed(42)
punkt_test <- createFolds(d$Type, k = 3, returnTrain = FALSE)
set.seed(42)
polygone$faltung <- NA_integer_
for (klasse in klassen) {
  i <- which(polygone$Type == klasse)
  polygone$faltung[i[sample.int(length(i))]] <- rep(1:3, length.out = length(i))
}
d$faltung_polygon <- polygone$faltung[match(d$poly_id, polygone$poly_id)]
polygon_test <- setNames(lapply(1:3, function(k) which(d$faltung_polygon == k)), paste0("Fold", 1:3))
faltungen <- list(punkte = punkt_test, polygone = polygon_test)
write.csv(d, file.path(z, "trainingsdaten.csv"), row.names = FALSE)
saveRDS(lapply(faltungen, function(test) {
  list(test = test, train = lapply(test, function(i) setdiff(seq_len(nrow(d)), i)))
}), file.path(z, "faltungen.rds"))
gesamt <- list()
for (pruefung in names(faltungen)) {
  test <- faltungen[[pruefung]]
  train <- lapply(test, function(i) setdiff(seq_len(nrow(d)), i))
  stopifnot(identical(sort(as.integer(unlist(test))), seq_len(nrow(d))))
  if (pruefung == "polygone") {
    stopifnot(all(vapply(seq_along(test), function(i) {
      !length(intersect(d$poly_id[train[[i]]], d$poly_id[test[[i]]]))
    }, logical(1))))
  }
  ctrl <- trainControl(method = "cv", index = train, indexOut = test,
                        savePredictions = "final", classProbs = TRUE,
                        allowParallel = FALSE)
  set.seed(42)
  modell <- caret::train(x = d[, wald_variablen], y = d$Type,
                         method = "rf", ntree = 500,
                         tuneGrid = data.frame(mtry = 3), importance = TRUE,
                         trControl = ctrl)

  # Güte nur aus Vorhersagen zurückgehaltener Punkte, niemals aus fitted values.
  cv <- modell$pred[order(modell$pred$rowIndex), ]
  stopifnot(!anyDuplicated(cv$rowIndex), identical(as.integer(cv$rowIndex), seq_len(nrow(d))))
  guete <- wald_guete(cv$pred, cv$obs, klassen)
  ordner <- file.path(z, pruefung)
  wald_guete_speichern(guete, ordner)
  write.csv(cv, file.path(ordner, "cv_vorhersagen.csv"), row.names = FALSE)
  fehler <- punkte
  fehler$vorhersage <- as.character(cv$pred)
  fehler$richtig <- cv$pred == cv$obs
  fehler$faltung <- cv$Resample
  st_write(fehler, file.path(ordner, "testfehler.gpkg"), delete_dsn = TRUE, quiet = TRUE)
  saveRDS(modell, file.path(ordner, "modell.rds"))
  gesamt[[pruefung]] <- data.frame(pruefung = pruefung, guete$gesamt)
  cat("\nGüteprüfung:", pruefung, "\n")
  print(guete$matrix)
  print(guete$klassen)
  print(guete$gesamt)
  if (pruefung == "polygone") {
    saveRDS(modell, file.path(z, "modell.rds"))
    saveRDS(list(variablen = wald_variablen, klassen = klassen,
                 bezug = read.csv("data/waldaufnahmen.csv"),
                 poly_id = d$poly_id, faltung = d$faltung_polygon), file.path(z, "modellbezug.rds"))
    imp <- varImp(modell, scale = FALSE)$importance
    write.csv(data.frame(praediktor = rownames(imp), imp), file.path(z, "variablenwichtigkeit.csv"), row.names = FALSE)
    write.csv(data.frame(baum = seq_len(nrow(modell$finalModel$err.rate)), modell$finalModel$err.rate),
              file.path(z, "oob_fehler.csv"), row.names = FALSE)
    karte <- wald_karte(x, modell, klassen, file.path(z, "uniwald_klassen.tif"))
    png(file.path(z, "uniwald_klassen.png"), width = 1500, height = 1000)
    plot(karte, col = hcl.colors(length(klassen), "Dark 3"), main = "Universitätswald · Landbedeckung und Baumarten")
    plot(st_geometry(f), add = TRUE, border = "black", lwd = 0.4)
    dev.off()
  }
}
write.csv(do.call(rbind, gesamt), file.path(z, "guetevergleich.csv"), row.names = FALSE)
writeLines(capture.output(sessionInfo()), file.path(z, "sessionInfo.txt"))
print(stichprobe)
print(do.call(rbind, gesamt))
