Die vier Blöcke werden als getrennte RStudio-Projekte ausgeliefert.

| Block | Archiv | Projektstart |
|---|---|---|
| 1 | `assets/block1_daten_vegetation.zip` | Sentinel-Basis, Qualitätsprüfung, NDVI/kNDVI |
| 2 | `assets/block2_landschaftsmuster.zip` | Muster, Signaturen, Suche und Skalen; Regionalisierung separat |
| 3 | `assets/block3_lai.zip` | Lineares Modell, räumliche CV und AOA mit lokalen EON-Daten |
| 4 | `assets/block4_veraenderung.zip` | Sentinel-Basis und R-Referenz für OTB |

`tools/build_block_projects.py` führt jedes `01_start.R` im temporären
Projekt aus und rendert die vollständigen Block-Unterlagen als HTML und PDF.
Es prüft alle Einzeldateien und das fertige Archiv auf die Grenze von 100 MiB.
Die Dateinamen der Kursskripte bestehen aus Block, Reihenfolge und Aufgabe.
Alte Namen werden ausschließlich in `tools/script_names.py` zur Migration
vorhandener Downloadarchive geführt.

Nach Änderungen an Materialien oder Skripten:

```sh
python3 tools/build_sitzung01.py
python3 tools/build_block_projects.py --migrate-legacy --block 1
python3 tools/build_muster_10km.py
python3 tools/build_downloads.py
python3 tools/build_block_projects.py
quarto render
python3 tests/check_block_projects.py
python3 tests/check_materials.py --site docs
```

Für einen einzelnen neuen Block genügt `--block 1`, `--block 2` usw.
Die Daten für Block 3 stehen in `data/block3_lai/`; ihre Herkunft und die
EON-Quelllizenz werden im Paket mitgeliefert. Die OTB-Installation und der
zusätzliche Sentinel-Termin in WS10 bleiben eigene Übungsschritte.

Die verbindlichen Quellen sind `index.qmd`, `pages/`, `slides/` und `scripts/`.

Der Einstieg mit CORINE und Sentinel im 10-km-Kontext steht in
`pages/kapitel/_ws-04-nachtrag.qmd`. Der Reiter zur Datenakquise erläutert
`tools/prepare_muster_10km.py`. Das Skript verwendet das vorhandene
CORINE-Raster und die gespeicherten Sentinel-Item-Metadaten.

```sh
python3 tools/prepare_muster_10km.py --corine-raster /Pfad/U2018_CLC2018_V2020_20u1.tif
python3 tools/build_muster_10km.py
```

Der Paketbau führt `scripts/block2_01_muster_und_ndvi.R` und `scripts/block2_02_corine_signaturen.R` im temporären Projekt aus,
rendert das Lehrmaterial und übernimmt die Abbildungen nach `assets/muster_10km/`.
Das Projekt-ZIP enthält Eingaben, Skripte, Tabellen, Abbildungen und das
Lehrmaterial als HTML und PDF. Der Build benötigt `terra`,
`landscapemetrics`, `jsonlite`, `comat` und Quarto mit LaTeX.

das Signaturskript ergänzt die CORINE-Nachbarschaftstabellen und normierten
Kookkurrenzvektoren nach Nowosad. Es hält alle sieben Klassen und 28
ungeordneten Klassenpaare fest und prüft Paarzahlen, Normalisierung und
die Übereinstimmung der rekonstruierten H-/U-Werte mit das Kennwerte- und NDVI-Skript.

das Suchskript vergleicht die CORINE-Signaturen mit Jensen–Shannon. Die Funktion
in `scripts/block2_hilfsfunktionen.R` verwendet Logarithmen zur Basis 2 und
gleiche Gewichte. Die Distanz ist die Quadratwurzel der Divergenz.
`Rscript tests/check_muster_js.R` prüft bekannte Werte, Nullanteile,
Symmetrie und die Reihenfolge der Signaturkomponenten. Das Projekt
speichert Referenzsuche, Distanzmatrix und Beiträge der Klassenpaare.

das Vergleichsskript vergleicht die sieben Klassenanteile mit den 28 Paaranteilen.
Neben den Suchrängen speichert es die Rangkorrelation und das nach einem
expliziten Kriterium ausgewählte Paar gleicher Klassenanteile (46/48).

das Skalenskript hält für den Vergleich von 1-, 2- und 5-km-Fenstern die
100-m-Zellgröße, Klassen und Vierer-Nachbarschaft fest. Alle drei Suchen
verwenden dieselben 36 vollständigen Fensterzentren und Referenz 25.
Nachbarschaften werden je Fenster neu gezählt. Die Tabellen halten auch
Fenstergrenzen und Überlappung mit der Referenz fest.

Die Kursnavigation umfasst die Startseite und vier Kapitel unter `pages/kapitel/`.
Die übernommenen Arbeitsaufträge stehen dort in `_ws-*.qmd` und werden mit
Quarto-Includes eingebunden. Die bisherigen Seiten unter `pages/ws/` verwenden
dieselben Inhalte für ihre Einzel-PDFs und leiten im Browser zum Kapitelabschnitt
weiter. Änderungen am Aufgabentext erfolgen in den Includes.

Warmup, Folien und Klimazusätze sind aus den zugehörigen Kapiteln erreichbar.
`tools/course_sources.py` löst die Includes für die Downloadpakete auf, damit
die exportierten Arbeitsblätter vollständig bleiben.

Nach Änderungen zuerst die Downloadpakete und anschließend die Website erneuern:

```sh
python3 tools/build_downloads.py
python3 tests/check_materials.py
Rscript tests/check_r_workflows.R
Rscript tests/check_earthsearch.R
Rscript tests/check_warmup.R
Rscript tests/check_block2.R
quarto render
python3 tests/check_materials.py --site docs
```

Die R-Prüfung verwendet synthetische Daten unter `/tmp`; sie führt keine CDSE-Anmeldung und keinen Satellitendownload aus. Sie prüft das Zielgitter, kategoriales Resampling, AOI-Abdeckung, Pixelzählung, den beschreibenden Trend und den NDVI/kNDVI-Flächenvergleich. Für einen CDSE-Liveabruf werden persönliche CDSE-Zugangsdaten benötigt. OTB muss für Worksheet 11 zusätzlich installiert sein.

Im Kapitel zum Sentinel-Abruf stehen CDSE und Earth Search als Tabs. Der
öffentliche COG-Zugang verwendet `scripts/block1_03_sentinel_earth_search.R`. Der
zusätzliche Test prüft STAC-Skalierung, BOA-Offsets, SCL und das Ausgabeformat
an lokalen Eingaben. `check_materials.py` prüft auch die GitHub-Grenze von
100 MiB für jede zum Repository gehörende Datei.

`assets/Archive.zip` erhält seine Eingangsdaten, übernimmt aber die aktuellen Warmup-Skripte und die aktuelle Startanleitung. Die nummerierten Sentinel-ZIPs bleiben als kompatible Kopien erhalten. Quellenkopien in `assets/advanced_gi_kursueberblick/` und `sentinel_ws02 (2)/` werden ebenfalls aus `pages/ws/` erzeugt.

Für Block 2 im Installationsskript `block <- 2` wählen. `check_block2.R` prüft mit synthetischen Daten die Umordnung, Fenstermaße, Klimavorbereitung, Segmentierungen und Bewertung. Nur der WorldClim-Download wird im Test ersetzt.

Der Nachtrag in `pages/kapitel/_ws-04-nachtrag.qmd` enthält die Burgwald-Einführung und dokumentiert die Datenvorbereitung in einem eigenen Reiter. Das ursprüngliche `assets/landscape_metrics_2024_original.zip` bleibt als Quellenmaterial verfügbar. `Rscript tests/check_landscape_2024.R` prüft das Skript zur Originalübung 2024 mit dessen Originaldaten.

Die beiden Burgwald-ZIPs werden aus den lokalen Sentinel-, CLC5- und Höhendaten einschließlich der berechneten Ausgaben gebaut. Änderungen an Skripten oder WS04–06 vor dem Rendern übernehmen.

```sh
python3 tools/build_block1_project.py
python3 tools/build_block1_project.py --regionalisierung
```

Für den zweiten Build werden `terra`, `sf`, `landscapemetrics` und `supercells` benötigt. Die Skripte rechnen im Projektordner. Die Eingaben und Abrufe stehen in `data/block1_beispiel/DATENQUELLEN.txt` und `data/block2_burgwald/DATENQUELLEN_REGIONALISIERUNG.txt`.
