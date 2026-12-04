#!/usr/bin/env python3
"""Build and execute a Burgwald RStudio project from real local inputs.
Data acquisition is separate: tools/prepare_block1_data.py. No credentials in ZIP.
"""
import argparse
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import zipfile
from course_sources import read_source

ROOT = Path(__file__).resolve().parents[1]
DATA = ROOT/'data/block1_beispiel'


def build(regionalisierung=False):
    project_name = 'burgwald_regionalisierung' if regionalisierung else 'block1_burgwald'
    target = ROOT/'assets'/('burgwald_regionalisierung.zip' if regionalisierung
                            else 'block1_burgwald_projekt.zip')
    with tempfile.TemporaryDirectory(prefix='burgwald-projekt-') as tmp:
        project = Path(tmp)/project_name
        shutil.copytree(DATA, project/'data')
        (project/'scripts').mkdir()
        for name in ('00_kurspakete_installieren.R', 'block1_02_sentinel_cdse.R', 'block1_03_sentinel_earth_search.R', 'block1_04_ndvi_berechnen.R',
                     'block1_06_zeitreihe_beschreiben.R', 'block1_05_datenabdeckung_pruefen.R', 'block1_07_ndvi_kndvi_vergleichen.R',
                     'block2_07_ndvi_regionen.R'):
            shutil.copy2(ROOT/'scripts'/name, project/'scripts'/name)
        blocks = re.findall(r'```\{r[^}]*\}\s*\n(.*?)\n```',
                            read_source(ROOT/'pages/ws/ws-01.qmd'), re.S)
        buffer_script = next(x for x in blocks if 'puffer_m <- 100' in x and 'st_write' in x)
        (project/'scripts/block1_01_gebiet_und_puffer.R').write_text(buffer_script+'\n')
        (project/f'{project_name}.Rproj').write_text(
            'Version: 1.0\nRestoreWorkspace: No\nSaveWorkspace: No\nAlwaysSaveHistory: No\n'
            'Encoding: UTF-8\nUseSpacesForTab: Yes\nNumSpacesForTab: 2\n')
        (project/'01_start.R').write_text('''# Projekt über block1_burgwald.Rproj öffnen, dann dieses Skript ausführen.
# Die Daten liegen lokal vor. Fehlende Pakete zuerst mit Skript 00 installieren.
for (p in c("sf", "terra")) {
  if (!requireNamespace(p, quietly = TRUE)) stop("Paket fehlt: ", p, "; Skript 00 ausführen.")
}
dir.create("output", showWarnings = FALSE)
source("scripts/block1_01_gebiet_und_puffer.R")
source("scripts/block1_04_ndvi_berechnen.R")
source("scripts/block1_05_datenabdeckung_pruefen.R")
source("scripts/block1_06_zeitreihe_beschreiben.R")
source("scripts/block1_07_ndvi_kndvi_vergleichen.R")
cat("Block 1: Ergebnisse unter output/.\\n")
''')
        (project/'README_START_HERE.txt').write_text('''Block 1 – Burgwald: vollständiges Beispielprojekt

1. ZIP entpacken und block1_burgwald.Rproj in RStudio öffnen.
2. Falls Pakete fehlen: scripts/00_kurspakete_installieren.R ausführen (block <- 1).
3. 01_start.R abschnittsweise oder mit Source ausführen.
4. Ergebnisse liegen unter output/: Puffer, NDVI-Reihe, Datenabdeckung,
   Pixelzählung, beschreibende Zeitreihe und NDVI/kNDVI-Flächenvergleich.
   Die bereits berechneten Ergebnisse sind ebenfalls enthalten.
5. Für die Weiterführung: terra, sf und supercells installieren und
   scripts/block2_07_ndvi_regionen.R ausführen. Dessen Einstellungen und
   Vergleichsvarianten stehen in Worksheet 05/06 des Kurses.

Daten: fünf echte Sentinel-2-L2A-Ausschnitte, 2018–2022, 10-m-UTM-Gitter.
Bandfolge: B02, B03, B04, B08, SCL, dataMask. Reflexionen sind skaliert.
Die Bilder stammen aus öffentlichen Earth-Search/Element-84-COGs.
Es sind keine gespeicherten CDSE-Abrufe. Quellen und Metadaten: data/.
Die SCL stammt aus einem gröberen Ausgangsraster und wurde mit nächstem
Nachbarn übertragen. Die NDVI-Auswertung verwendet eine gemeinsame Maske.

Aufnahmetage liegen im Juni bzw. August. Unterschiede können auch mit
Sommerphase und Bildbedingungen zusammenhängen. Die Vergleichsflächen
wurden aus RGB und NDVI ausgewählt und sind keine unabhängigen Referenzen.
Die auffällige Fläche zeigt einen Unterschied; dessen Ursache ist ungeprüft.

Für einen neuen Abruf in einer Projektkopie zuerst data/sentinel/ archivieren.
Zugänge: scripts/block1_02_sentinel_cdse.R (CDSE mit persönlicher Anmeldung) oder
scripts/block1_03_sentinel_earth_search.R (öffentliche COGs). Beide werden im
Kurskapitel als Tabs erklärt. Zugangsdaten gehören außerhalb des Projekts.

Kurs: https://gisma-courses.github.io/a_gis_rs_2026/
''')
        required = ('output/ndvi_reihe.tif', 'output/ndvi_verlauf.csv',
                    'output/indices/flaechenvergleich.csv',
                    'output/pixel_counts/beobachtungs_counts.tif',
                    'output/zeitreihe/differenz_ende_start.tif')
        stages = ['01_start.R']
        if regionalisierung:
            add_regionalisierung(project)
            stages.append('02_regionalisierung.R')
            required += ('output/landschaftsregionen/250m/anteil_und_rand.gpkg',
                         'output/ndvi_segmente/form_alle/k25_c01.gpkg',
                         'output/regionenvergleich/250m/fensterpaar.csv',
                         'output/regionenvergleich/250m/abgrenzungen.png')
        log_path = Path(tempfile.gettempdir())/f'{project_name}-build.log'
        with log_path.open('w') as log:
            for stage in stages:
                subprocess.run(['Rscript', '--vanilla', stage], cwd=project, stdout=log,
                               stderr=subprocess.STDOUT, check=True)
        for result in required:
            if not (project/result).is_file():
                raise RuntimeError('Missing project result: '+result)
        archive = Path(tmp)/target.name
        with zipfile.ZipFile(archive, 'w', compression=zipfile.ZIP_DEFLATED) as z:
            for p in sorted(project.rglob('*')):
                if p.is_file():
                    info = zipfile.ZipInfo(project_name+'/'+str(p.relative_to(project)),
                                           date_time=(2026, 12, 2, 0, 0, 0))
                    info.external_attr = 0o100644 << 16
                    z.writestr(info, p.read_bytes(), compress_type=zipfile.ZIP_DEFLATED)
        if archive.stat().st_size >= 100 * 1024**2:
            raise RuntimeError('GitHub file limit reached. Split inputs into smaller data packages.')
        staged = target.with_suffix('.zip.tmp')
        shutil.copyfile(archive, staged)
        staged.replace(target)
        print('Projekt ausgeführt und gepackt:', target.name, target.stat().st_size, 'Bytes')


def add_regionalisierung(project):
    for path in (ROOT/'data/block2_burgwald').iterdir():
        shutil.copy2(path, project/'data'/path.name)
    for name in ('block2_zusatz_landscape_metrics_2024.R', 'block2_06_landschaftsregionen.R',
                 'block2_08_regionen_vergleichen.R'):
        shutil.copy2(ROOT/'scripts'/name, project/'scripts'/name)
    nachtrag = project/'nachtrag'
    nachtrag.mkdir()
    for name in ('landscape_metrics_2024_original.zip', 'landscape_metrics_2024_quelle.txt'):
        shutil.copy2(ROOT/'assets'/name, nachtrag/name)
    write_worksheets(project)
    (project/'02_regionalisierung.R').write_text('''# WS04–06: ausführen, sobald die NDVI-Reihe aus Block 1 vorliegt.
for (p in c("terra", "sf", "landscapemetrics", "supercells")) {
  if (!requireNamespace(p, quietly = TRUE)) stop("Paket fehlt: ", p)
}
source("scripts/block2_06_landschaftsregionen.R")
source("scripts/block2_07_ndvi_regionen.R")
ndvi_segmentieren(zentrieren = TRUE)
ndvi_segmentieren(abgrenzung = "start")
source("scripts/block2_08_regionen_vergleichen.R")
''')
    (project/'README_START_HERE.txt').write_text('''Burgwald · Block 1 und Regionalisierung

1. ZIP entpacken und burgwald_regionalisierung.Rproj in RStudio öffnen.
2. Berechnete Ergebnisse stehen in output/. QGIS kann die TIFs und GPKGs
   direkt öffnen. Sentinel-RGB: Bänder 3, 2 und 1. SCL: Band 5.
3. Falls Pakete fehlen, einmal in R ausführen:
   install.packages(c("terra", "sf", "landscapemetrics", "supercells"))
4. 01_start.R berechnet Block 1 aus den fünf lokalen Sentinel-Aufnahmen.
   02_regionalisierung.R berechnet WS04–06 aus der vorhandenen NDVI-Reihe,
   CLC5 2018 und dem Höhenmodell. Dafür ist kein Datenabruf nötig.

Nachtrag: nachtrag/landscape_metrics_2024_original.zip separat entpacken.
          Es enthält die Originalübungen, Lösungen und Beispieldaten.
Die Arbeitsblätter für diesen Kurs liegen unter worksheets/.
WS04: output/landschaftsregionen/250m/ und
      output/regionenvergleich/250m/fensterpaar.csv
WS05: output/ndvi_segmente/
WS06: output/regionenvergleich/250m/

Datengrundlage und Bearbeitung stehen in data/DATENQUELLEN.txt und
data/DATENQUELLEN_REGIONALISIERUNG.txt. Die fünf Sentinel-Termine sind
ausgewählte Sommerbeobachtungen aus 2018–2022, keine dichte Zeitreihe.
Neue Abrufe gehören in eine Projektkopie. Zugang über CDSE oder Earth Search
mit scripts/block1_02_sentinel_cdse.R bzw. scripts/block1_03_sentinel_earth_search.R.

Kursmaterialien: https://gisma-courses.github.io/a_gis_rs_2026/
''')


def write_worksheets(project):
    worksheets = project/'worksheets'
    worksheets.mkdir(exist_ok=True)
    if (ROOT/'assets/muster_10km').exists():
        shutil.copytree(ROOT/'assets/muster_10km', worksheets/'figures/muster_10km', dirs_exist_ok=True)
    names = ('ws-04-nachtrag', 'mustersuche-skalen', 'sentinel-muster', 'ws-04', 'ws-05', 'ws-06')
    for name in names:
        _, front_matter, body = read_source(ROOT/'pages/ws'/f'{name}.qmd').split('---', 2)
        title = next(line for line in front_matter.splitlines() if line.startswith('title: '))
        body = body.replace('../../assets/burgwald_regionalisierung.zip', '../README_START_HERE.txt')
        body = body.replace('../../assets/block2_landschaftsmuster.zip',
                            'https://gisma-courses.github.io/a_gis_rs_2026/assets/block2_landschaftsmuster.zip')
        body = body.replace('../../assets/burgwald_muster_10km.zip',
                            'https://gisma-courses.github.io/a_gis_rs_2026/assets/burgwald_muster_10km.zip')
        body = body.replace('../../assets/muster_10km/', 'figures/muster_10km/')
        body = body.replace('../../assets/landscape_metrics_', '../nachtrag/landscape_metrics_')
        for script in ('block2_01_muster_und_ndvi.R', 'block2_02_corine_signaturen.R', 'block2_03_corine_mustersuche.R',
                       'block2_04_klassen_und_nachbarschaften.R', 'block2_05_skalen_vergleichen.R', 'block2_hilfsfunktionen.R'):
            body = body.replace('../../scripts/'+script,
                                'https://gisma-courses.github.io/a_gis_rs_2026/scripts/'+script)
        body = body.replace('../../scripts/', '../scripts/').replace('```{r}', '```r')
        body = body.replace('../../tools/prepare_muster_10km.py',
                            'https://gisma-courses.github.io/a_gis_rs_2026/tools/prepare_muster_10km.py')
        # Chapter links become local worksheet links when that section is bundled.
        for sheet, anchor in (('ws-04-nachtrag', 'landscape-metrics'),
                              ('ws-04', 'sitzung-04'), ('ws-05', 'sitzung-05'),
                              ('ws-06', 'sitzung-06')):
            body = body.replace('../kapitel/burgwald-regionen.qmd#'+anchor, sheet+'.md')
        body = re.sub(r'\.\./kapitel/([a-z-]+)\.qmd',
                      lambda match: 'https://gisma-courses.github.io/a_gis_rs_2026/pages/kapitel/'+match[1]+'.html', body)
        body = body.replace('../ws/ws-', 'ws-')
        for sheet in names:
            body = re.sub(r'\('+re.escape(sheet)+r'\.qmd(?=[)#])', '('+sheet+'.md', body)
        body = re.sub(r'\((ws-[\w-]+)\.qmd\)',
                      r'(https://gisma-courses.github.io/a_gis_rs_2026/pages/ws/\1.html)', body)
        for figure, label in re.findall(r'!\[[^\]]*\]\(([^)]+)\)\{#(fig-[^\s}]+)[^}]*\}', body):
            body = body.replace('@'+label, '[Abbildung]('+figure+')')
        body = re.sub(r'\{#fig-[^}]+\}', '', body)
        body = re.sub(r'```\{=latex\}.*?```', '', body, flags=re.S)
        body = body.replace(':::: {.panel-tabset}', '').replace('\n::::\n', '\n')
        (worksheets/f'{name}.md').write_text('# '+title.split('"')[1]+'\n'+body)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--regionalisierung', action='store_true',
                        help='add Block 2 data, exercises and computed regions')
    build(parser.parse_args().regionalisierung)
