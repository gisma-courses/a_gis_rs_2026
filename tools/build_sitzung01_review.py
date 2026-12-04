#!/usr/bin/env python3
"""Build the separate, unapproved Session 1 example without replacing course projects."""
from pathlib import Path
import os
import shutil
import subprocess
import tempfile
import zipfile

ROOT = Path(__file__).resolve().parents[1]
NAME = 'block1_sitzung01'
TARGET = ROOT/'assets/entwurf_block1_sitzung01.zip'

def build():
    with tempfile.TemporaryDirectory(prefix='sitzung01-') as tmp:
        project = Path(tmp)/NAME
        (project/'data').mkdir(parents=True)
        (project/'scripts').mkdir()
        shutil.copyfile(ROOT/'data/block1_beispiel/aoi.gpkg', project/'data/aoi.gpkg')
        shutil.copyfile(ROOT/'entwuerfe/sitzung01/scripts/block1_01_gebiet_und_puffer.R',
                        project/'scripts/block1_01_gebiet_und_puffer.R')
        (project/f'{NAME}.Rproj').write_text('Version: 1.0\nRestoreWorkspace: No\nSaveWorkspace: No\nAlwaysSaveHistory: No\nEncoding: UTF-8\n')
        (project/'README.md').write_text('''# Block 1 · Sitzung 1 · Entwurf zur Abnahme

Projekt vollständig entpacken und block1_sitzung01.Rproj öffnen.
Bei Bedarf sf mit install.packages("sf") installieren.
scripts/block1_01_gebiet_und_puffer.R abschnittsweise ausführen.
Für die zweite Variante puffer_m von 100 auf 500 ändern und erneut ausführen.
Die beiden berechneten Varianten liegen bereits unter output/.

data/aoi.gpkg ist das vorhandene gültige Untersuchungsgebiet des Burgwald-
Projekts. Es ist eine Arbeitsfläche, keine kartierte Waldgrenze.
Es enthält ein Polygon in EPSG:32632 mit 16,302175 km² Fläche.
Die alte burgwald_hull.GPKG wird für die Berechnung nicht verwendet.

Dies ist der getrennte Entwurf von Sitzung 1. Die bisherigen Blockarchive
werden erst nach der Abnahme dieser Sitzung fachlich angepasst.
''')
        runner = '''p <- "scripts/block1_01_gebiet_und_puffer.R"
source(p)
code <- readLines(p, encoding = "UTF-8")
code <- sub("puffer_m <- 100", "puffer_m <- 500", code, fixed = TRUE)
eval(parse(text = code))
'''
        env = os.environ.copy(); env['TZ'] = 'Europe/Berlin'
        with open('/tmp/sitzung01-projekt.log', 'w') as log:
            subprocess.run(['Rscript', '--vanilla', '-e', runner], cwd=project, env=env,
                           stdout=log, stderr=subprocess.STDOUT, check=True)
        staged = TARGET.with_suffix('.zip.tmp')
        with zipfile.ZipFile(staged, 'w', zipfile.ZIP_DEFLATED) as z:
            for p in sorted(project.rglob('*')):
                if p.is_file():
                    info = zipfile.ZipInfo(NAME+'/'+str(p.relative_to(project)), date_time=(2026, 12, 3, 0, 0, 0))
                    info.external_attr = 0o100644 << 16
                    z.writestr(info, p.read_bytes(), compress_type=zipfile.ZIP_DEFLATED)
        if staged.stat().st_size >= 100*1024**2:
            raise RuntimeError('Project exceeds GitHub file limit')
        staged.replace(TARGET)
        print('Separate session draft executed and packed:', TARGET.name)

if __name__ == '__main__':
    build()
