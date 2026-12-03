# Fachliche Grenzfälle und Namenszuordnung der gemeinsamen JS-Berechnung.
source("scripts/block2_hilfsfunktionen.R")
nah <- c(A = 0.5, B = 0.5, C = 0)
fern <- c(A = 0, B = 0, C = 1)
stopifnot(js_distanz(nah, nah) == 0, js_distanz(nah, fern) == 1,
          js_distanz(nah, fern) == js_distanz(fern, nah),
          abs(js_distanz(c(1, 0), c(0.5, 0.5)) - 0.557923045284144) < 1e-12)
fehler <- function(expr) inherits(tryCatch(expr, error = identity), "error")
stopifnot(fehler(js_distanz(nah, fern[c(3, 2, 1)])),
          fehler(js_distanz(c(NA, 1), c(0, 1))),
          fehler(js_distanz(c(-0.2, 1.2), c(0, 1))),
          fehler(js_distanz(c(2, 0), c(0, 1))))
# Einklassige Szenen bleiben vergleichbar; die Klassenidentität ist entscheidend.
stopifnot(js_distanz(c(`311` = 1, `312` = 0), c(`311` = 0, `312` = 1)) == 1)
cat("PASS: JS identity, symmetry, disjoint supports, known value and input validation\n")
