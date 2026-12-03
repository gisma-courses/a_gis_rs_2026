lai_praediktoren <- function() {
  x <- terra::rast("data/sentinel_uniwald.grd")
  names(x) <- sub(".*_(B[0-9]{2})$", "\\1", names(x))
  x
}
lai_rf <- function(d, variablen, faltungen) {
  stopifnot(!any(c("LAI", "ID", "ref_zeile") %in% variablen))
  ctrl <- caret::trainControl(method = "cv", index = faltungen$train, indexOut = faltungen$test,
                              savePredictions = "final", allowParallel = FALSE)
  set.seed(42)
  caret::train(x = d[, variablen, drop = FALSE], y = d$LAI, method = "rf",
               ntree = 500, tuneGrid = data.frame(mtry = 3), importance = TRUE, trControl = ctrl)
}
lai_fehler <- function(modell) {
  p <- modell$pred
  stopifnot(!anyDuplicated(p$rowIndex), setequal(p$rowIndex, seq_len(nrow(modell$trainingData))))
  m <- function(v) data.frame(rmse = sqrt(mean((v$pred - v$obs)^2)),
                              mae = mean(abs(v$pred - v$obs)), bias = mean(v$pred - v$obs), n = nrow(v))
  rbind(data.frame(faltung = "gesamt", m(p)),
        do.call(rbind, lapply(split(p, p$Resample), function(v) data.frame(faltung = as.character(v$Resample[1]), m(v)))))
}
