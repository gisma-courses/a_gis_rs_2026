#!/usr/bin/env python3
"""Execute and package the self-contained 10-km Nowosad teaching example."""
from pathlib import Path
import csv
import os
import re
import shutil
import subprocess
import tempfile
import zipfile
from course_sources import read_source

ROOT = Path(__file__).resolve().parents[1]
NAME = 'burgwald_muster_10km'
TARGET = ROOT/'assets'/f'{NAME}.zip'
LIMIT = 100 * 1024**2
SCRIPTS = ('block2_01_muster_und_ndvi.R', 'block2_02_corine_signaturen.R', 'block2_03_corine_mustersuche.R',
           'block2_04_klassen_und_nachbarschaften.R', 'block2_05_skalen_vergleichen.R')
FIGURES = ('gebiet', 'szenen_corine', 'kategorien_xy', 'corine_signatur_weg',
           'corine_signaturen', 'corine_js_suche', 'corine_js_beispiele',
           'corine_komposition_xy', 'corine_gleiche_anteile',
           'corine_skalen_karten', 'corine_skalen_rang', 'corine_skalen_ausschnitte',
           'sentinel_profile', 'sentinel_xy', 'sentinel_suche')


def build():
    with tempfile.TemporaryDirectory(prefix='muster-projekt-') as tmp:
        project = Path(tmp)/NAME
        (project/'scripts').mkdir(parents=True)
        shutil.copytree(ROOT/'data/muster_10km', project/'data/muster_10km')
        for name in (*SCRIPTS, 'block2_hilfsfunktionen.R'):
            shutil.copy2(ROOT/'scripts'/name, project/'scripts'/name)
        (project/'tools').mkdir()
        shutil.copy2(ROOT/'tools/prepare_muster_10km.py', project/'tools/prepare_muster_10km.py')
        (project/f'{NAME}.Rproj').write_text(
            'Version: 1.0\nRestoreWorkspace: No\nSaveWorkspace: No\nAlwaysSaveHistory: No\n'
            'Encoding: UTF-8\nUseSpacesForTab: Yes\nNumSpacesForTab: 2\n')
        (project/'01_start.R').write_text('''# Projekt über burgwald_muster_10km.Rproj öffnen.
# Bei fehlenden Paketen einmal ausführen:
# install.packages(c("terra", "landscapemetrics", "jsonlite", "comat"))
''' + ''.join(f'source("scripts/{name}")\n' for name in SCRIPTS))
        (project/'README_START_HERE.txt').write_text('''Burgwald · Kategoriale und kontinuierliche Muster

ZIP entpacken und burgwald_muster_10km.Rproj in RStudio öffnen.
Die Einführung liegt als lehrmaterial.html und lehrmaterial.pdf vor.
01_start.R berechnet Karten, Tabellen und Abbildungen neu.
Benötigte Pakete: terra, landscapemetrics, jsonlite und comat.
Bei Bedarf einmal in R ausführen:
install.packages(c("terra", "landscapemetrics", "jsonlite", "comat"))

Eingaben: data/muster_10km/. Ergebnisse: output/muster_10km/.
Alle Eingangsdaten liegen lokal vor. Die Herkunft und Verarbeitung stehen
in data/muster_10km/DATENQUELLEN.txt und herkunft.json.

Gebiet 10 × 10 km. 100 Szenen von jeweils 1 km².
CORINE 2018 als 100-m-Raster. Sentinel-2 an fünf Terminen, Rot/NIR 10 m,
SCL ursprünglich 20 m. Für die Beispiele werden mit set.seed(42) sechs
Szenen zufällig aus allen 100 gezogen. Die ausgewählten IDs sind
18, 25, 49, 65, 74 und 100. Sie gelten für alle Darstellungen.
Skript 14 führt von den CORINE-Nachbarschaftstabellen zu den normierten
Signaturen. Klassenpaare und Nullwerte bleiben in allen Szenen gleich geordnet.
Skript 15 vergleicht die Signaturen mit Jensen-Shannon. Die Distanz ist
die Quadratwurzel der Divergenz; beide Werte stehen in der Ergebnistabelle.
Skript 16 stellt die Suche nach Klassenanteilen und Nachbarschaften gegenüber.
Ein Paar mit identischen Klassenanteilen zeigt die zusätzliche Information.
Skript 17 vergleicht 1-, 2- und 5-km-Fenster bei unverändert 100 m Zellgröße.
Alle Größen verwenden dieselben 36 Mittelpunkte und die Referenz 25.
Fensterüberlappung und Grenzen werden in den Ergebnistabellen ausgewiesen.

Methodengrundlage: Jakub Nowosad, EON Summer School 2024.
https://jakubnowosad.com/eon2024/
Kurs: https://gisma-courses.github.io/a_gis_rs_2026/
''')
        with open('/tmp/muster-10km-build.log', 'w') as log:
            subprocess.run(['Rscript', '--vanilla', '01_start.R'], cwd=project,
                           stdout=log, stderr=subprocess.STDOUT, check=True)
        output = project/'output/muster_10km'
        rows = list(csv.DictReader((output/'szenen_kennwerte.csv').open()))
        if len(rows) != 100 or any(int(r['n_clc']) != 100 or int(r['n_sentinel']) != 10000 for r in rows):
            raise RuntimeError('Unexpected scene areas or raster-cell counts')
        for name in FIGURES:
            if not (output/f'{name}.png').is_file():
                raise RuntimeError('Missing figure '+name)

        body = read_source(ROOT/'pages/kapitel/_ws-04-nachtrag.qmd').split('\n', 2)[2]
        body = body.replace('../../assets/muster_10km/', 'output/muster_10km/')
        body = body.replace('../../scripts/', 'scripts/')
        body = body.replace('../../tools/', 'tools/')
        body = body.replace('../../assets/block2_landschaftsmuster.zip', 'README_START_HERE.txt')
        body = body.replace('block2_landschaftsmuster.Rproj', 'burgwald_muster_10km.Rproj')
        body = re.sub(r'\.\./kapitel/([a-z-]+)\.qmd',
                      lambda match: 'https://gisma-courses.github.io/a_gis_rs_2026/pages/kapitel/'+match[1]+'.html', body)
        body = body.replace('../../assets/', 'https://gisma-courses.github.io/a_gis_rs_2026/assets/')
        # The standalone handout starts its content one heading level higher.
        body = re.sub(r'(?m)^(#{3,6}) ', lambda match: match[1][1:]+' ', body)
        header = '''---
title: "Kategoriale und kontinuierliche Muster"
subtitle: "Burgwald · 10 × 10 km · Methoden nach Jakub Nowosad"
lang: de
format:
  html:
    embed-resources: true
    html-math-method: mathml
    toc: true
  pdf:
    pdf-engine: lualatex
execute:
  eval: false
  echo: true
---

'''
        (project/'lehrmaterial.qmd').write_text(header+body)
        env = os.environ.copy()
        for key, folder in [('XDG_CACHE_HOME', 'muster-quarto-cache'), ('DENO_DIR', 'muster-quarto-deno'),
                            ('TEXMFVAR', 'muster-quarto-tex')]:
            env.setdefault(key, str(Path(tempfile.gettempdir())/folder))
        with open('/tmp/muster-10km-render.log', 'w') as log:
            subprocess.run(['quarto', 'render', 'lehrmaterial.qmd'], cwd=project, env=env,
                           stdout=log, stderr=subprocess.STDOUT, check=True)
        archive = Path(tmp)/TARGET.name
        with zipfile.ZipFile(archive, 'w', compression=zipfile.ZIP_DEFLATED) as z:
            for path in sorted(project.rglob('*')):
                if path.is_file():
                    if path.stat().st_size >= LIMIT:
                        raise RuntimeError('GitHub file size limit reached: '+str(path))
                    info = zipfile.ZipInfo(NAME+'/'+str(path.relative_to(project)), date_time=(2026, 12, 3, 0, 0, 0))
                    info.external_attr = 0o100644 << 16
                    z.writestr(info, path.read_bytes(), compress_type=zipfile.ZIP_DEFLATED)
        if archive.stat().st_size >= LIMIT:
            raise RuntimeError('Split project inputs before adding this ZIP to GitHub')
        staged = TARGET.with_suffix('.zip.tmp')
        shutil.copyfile(archive, staged)
        staged.replace(TARGET)
        figures = ROOT/'assets/muster_10km'
        figures.mkdir(exist_ok=True)
        for name in FIGURES:
            shutil.copy2(output/f'{name}.png', figures/f'{name}.png')
        print('Projekt ausgeführt, Lehrmaterial gerendert und gepackt:', TARGET.name,
              f'{TARGET.stat().st_size / 1024**2:.2f} MiB')


if __name__ == '__main__':
    build()
