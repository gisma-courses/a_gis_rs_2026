# CORINE-Signaturen mit Jensen-Shannon vergleichen.
# Voraussetzung: Skript 14. Alle Dateien liegen im entpackten Projekt.
source("scripts/muster_funktionen.R")
ausgabe <- "output/muster_10km"
signaturdaten <- read.csv(file.path(ausgabe, "corine_signaturen_breit.csv"), check.names = FALSE)
signaturmatrix <- as.matrix(signaturdaten[, -1])
rownames(signaturmatrix) <- signaturdaten$szene_id
stopifnot(nrow(signaturmatrix) == 100, ncol(signaturmatrix) == 28)
set.seed(42)
beispiele <- sort(sample.int(100, 6))
referenz_id <- beispiele[1]
referenz <- signaturmatrix[as.character(referenz_id), ]

# Nullanteile bleiben erhalten. Nur positive Anteile tragen zum Logarithmus bei.
distanzen <- js_matrix(signaturmatrix)
beitragsmatrix <- t(vapply(seq_len(nrow(signaturmatrix)), function(i) {
  js_beitraege(referenz, signaturmatrix[i, ])
}, numeric(ncol(signaturmatrix))))
colnames(beitragsmatrix) <- colnames(signaturmatrix)
suche_js <- data.frame(szene_id = signaturdaten$szene_id,
                        js_divergenz = rowSums(beitragsmatrix),
                        js_distanz = distanzen[as.character(referenz_id), ])
suche_js <- suche_js[order(round(suche_js$js_distanz, 12), suche_js$szene_id), ]
suche_js$rang <- NA_integer_
suche_js$rang[suche_js$szene_id != referenz_id] <- seq_len(99)
suche_js$rang[suche_js$szene_id == referenz_id] <- 0L
suche_js$referenz_id <- referenz_id
stopifnot(all(is.finite(distanzen)), all(distanzen >= 0 & distanzen <= 1 + 1e-12),
          all(diag(distanzen) == 0), isTRUE(all.equal(distanzen, t(distanzen))),
          max(abs(suche_js$js_divergenz - suche_js$js_distanz^2)) < 1e-12)
write.csv(suche_js, file.path(ausgabe, "corine_js_suche.csv"), row.names = FALSE)
write.csv(data.frame(szene_id = signaturdaten$szene_id, distanzen, check.names = FALSE),
          file.path(ausgabe, "corine_js_matrix.csv"), row.names = FALSE)
beitraege <- data.frame(referenz_id = referenz_id,
                         szene_id = rep(signaturdaten$szene_id, each = ncol(signaturmatrix)),
                         komponente = rep(colnames(signaturmatrix), times = nrow(signaturmatrix)),
                         p_referenz = rep(referenz, times = nrow(signaturmatrix)),
                         p_szene = as.vector(t(signaturmatrix)),
                         beitrag_divergenz = as.vector(t(beitragsmatrix)))
write.csv(beitraege, file.path(ausgabe, "corine_js_beitraege.csv"), row.names = FALSE)
cat("Jensen-Shannon-Distanz zur Referenzszene", referenz_id, "berechnet.\n")
print(head(suche_js, 6))
print(tail(suche_js, 3))
