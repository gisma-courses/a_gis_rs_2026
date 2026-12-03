# Gemeinsame Rechenschritte für die Mustervergleiche nach Nowosad.
# Jensen-Shannon mit gleichen Gewichten und Logarithmen zur Basis 2.
# https://drostlab.github.io/philentropy/reference/JSD.html

js_beitraege <- function(p, q) {
  if (!is.numeric(p) || !is.numeric(q) || !length(p) || length(p) != length(q) ||
      any(!is.finite(c(p, q))) || any(c(p, q) < 0) ||
      abs(sum(p) - 1) > 1e-10 || abs(sum(q) - 1) > 1e-10) {
    stop("JS benötigt gleich lange, vollständige, nichtnegative Vektoren mit Summe 1.")
  }
  if (!identical(names(p), names(q))) stop("Die Signaturkomponenten sind unterschiedlich geordnet.")
  m <- (p + q) / 2
  beitrag <- numeric(length(p))
  i <- p > 0
  beitrag[i] <- 0.5 * p[i] * log2(p[i] / m[i])
  i <- q > 0
  beitrag[i] <- beitrag[i] + 0.5 * q[i] * log2(q[i] / m[i])
  # Kleine negative Rundungsreste auf null setzen.
  setNames(pmax(0, beitrag), names(p))
}

js_distanz <- function(p, q) sqrt(sum(js_beitraege(p, q)))

js_matrix <- function(x) {
  stopifnot(is.matrix(x), nrow(x) > 1)
  d <- matrix(0, nrow(x), nrow(x), dimnames = list(rownames(x), rownames(x)))
  for (i in seq_len(nrow(x) - 1)) for (j in seq.int(i + 1, nrow(x))) {
    d[i, j] <- d[j, i] <- js_distanz(x[i, ], x[j, ])
  }
  d
}

corine_zeichnen <- function(r, legende, ...) {
  k <- terra::classify(r, cbind(legende$code, seq_len(nrow(legende))), others = NA)
  plot(k, col = legende$farbe, breaks = seq(0.5, nrow(legende) + 0.5),
       legend = FALSE, axes = FALSE, ...)
}
