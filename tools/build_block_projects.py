#!/usr/bin/env python3
"""Build one executable RStudio project with local data for each course block."""
from pathlib import Path
import os
import re
import shutil
import subprocess
import tempfile
import zipfile
from course_sources import read_source
from script_names import SCRIPT_NAMES

ROOT = Path(__file__).resolve().parents[1]
LIMIT = 100 * 1024**2
SITE = 'https://gisma-courses.github.io/a_gis_rs_2026/'
BLOCKS = {
    1: ('block1_daten_vegetation', 'burgwald-daten', 'Burgwald · Daten und Vegetationssignale'),
    2: ('block2_landschaftsmuster', 'burgwald-regionen', 'Burgwald · Landschaftsmuster und Regionen'),
    3: ('block3_lai', 'lai-vorhersage', 'LAI · Vorhersage und Gültigkeit'),
    4: ('block4_veraenderung', 'veraenderung-transfer', 'Veränderung und Transfer'),
}
BLOCK_LESSONS = {
    'burgwald-daten': ('01', '02', '02-zusatz', '03'),
    'burgwald-regionen': ('04-nachtrag', '04', '05', '06'),
    'lai-vorhersage': ('07', '08', '09'),
    'veraenderung-transfer': ('10', '11', '12'),
}
B1 = sorted(p.name for p in (ROOT/'scripts').glob('block1_*.R'))
B2 = sorted(p.name for p in (ROOT/'scripts').glob('block2_*.R'))
B3 = sorted(p.name for p in (ROOT/'scripts').glob('block3_*.R')
            if 'lai_' in p.name or p.name == 'block3_hilfsfunktionen.R')
B4 = sorted(p.name for p in (ROOT/'scripts').glob('block4_*.R'))
BASE = [
    'block1_01_gebiet_und_puffer.R', 'block1_04_ndvi_berechnen.R',
    'block1_05_datenabdeckung_pruefen.R', 'block1_06_zeitreihe_beschreiben.R',
    'block1_07_ndvi_kndvi_vergleichen.R',
]


def migrate_legacy_archive(path):
    """Update names in retained course archives, preserving their real data."""
    text_suffixes = {'.R', '.r', '.md', '.qmd', '.txt', '.py'}
    with zipfile.ZipFile(path) as old:
        entries = []
        changed = False
        for info in old.infolist():
            name, content = info.filename, old.read(info)
            for before, after in SCRIPT_NAMES.items():
                name = name.replace(before, after)
            if Path(name).suffix in text_suffixes:
                text = content.decode('utf-8')
                for before, after in SCRIPT_NAMES.items():
                    text = text.replace(before, after)
                content = text.encode('utf-8')
            if '/scripts/' in name or name.startswith('scripts/'):
                source = ROOT/'scripts'/Path(name).name
                if source.is_file():
                    content = source.read_bytes()
            changed |= name != info.filename or content != old.read(info)
            entries.append((name, content))
    if not changed:
        return
    stage = path.with_suffix('.zip.tmp')
    with zipfile.ZipFile(stage, 'w', zipfile.ZIP_DEFLATED) as z:
        for name, content in entries:
            z.writestr(name, content)
    stage.replace(path)


def unpack(archive, target, exclude=()):
    with zipfile.ZipFile(ROOT/'assets'/archive) as z:
        for info in z.infolist():
            if info.is_dir():
                continue
            rel = Path(*Path(info.filename).parts[1:])
            if not rel.parts or '..' in rel.parts or rel.parts[0] in exclude or rel.suffix == '.Rproj':
                continue
            p = target/rel
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_bytes(z.read(info))


def start_file(path, scripts, packages):
    header = '# RStudio-Projekt öffnen; Arbeitsverzeichnis ist der Projektordner.\n'
    header += 'pakete <- c('+', '.join('"'+p+'"' for p in packages)+')\n'
    header += 'fehlen <- pakete[!vapply(pakete, requireNamespace, logical(1), quietly = TRUE)]\n'
    header += 'if (length(fehlen)) stop("Pakete fehlen: ", paste(fehlen, collapse = ", "), "; 00_pakete_installieren.R ausführen.")\n'
    path.write_text(header+''.join(f'source("scripts/{name}")\n' for name in scripts))


def material(project, chapter, title):
    source = ROOT/'pages/kapitel'/f'{chapter}.qmd'
    body = read_source(source).split('---', 2)[2]
    # Website block pages are short overviews. Offline block handouts still
    # contain the lessons, whose relative paths share the overview directory.
    body += '\n\n' + '\n\n'.join(
        read_source(source.parent/f'_ws-{lesson}.qmd')
        for lesson in BLOCK_LESSONS[chapter]
    )
    folder = project/'material'; folder.mkdir(exist_ok=True)

    def link(match):
        image, label, address = match.groups()
        if re.match(r'\w+://|mailto:|#', address):
            return match[0]
        base, sep, anchor = address.partition('#')
        target = (source.parent/base).resolve()
        if image:
            if not target.is_file():
                raise RuntimeError('Missing teaching figure: '+str(target))
            figures = folder/'figures'; figures.mkdir(exist_ok=True)
            shutil.copyfile(target, figures/target.name)
            address = 'figures/'+target.name
        elif target.name == project.name+'.zip':
            address = '../README.md'
        elif target.parent.name == 'scripts' and (project/'scripts'/target.name).is_file():
            address = '../scripts/'+target.name
        elif target.parent.name == 'tools' and (project/'tools'/target.name).is_file():
            address = '../tools/'+target.name
        elif target == source and anchor:
            address = '#'+anchor
        else:
            rel = target.relative_to(ROOT)
            if target.suffix == '.qmd':
                rel = rel.with_suffix('.html')
            address = SITE+str(rel)+(sep+anchor if sep else '')
        return f'{image}[{label}]({address})'

    body = re.sub(r'(!?)\[([^\]]*)\]\(([^)]+)\)', link, body)
    header = f'''---
title: "{title}"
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
    (folder/'lehrmaterial.qmd').write_text(header+body)
    env = os.environ.copy()
    env.setdefault('XDG_CACHE_HOME', '/tmp/muster-quarto-cache')
    env.setdefault('DENO_DIR', '/tmp/muster-quarto-deno')
    env.setdefault('TEXMFVAR', '/tmp/muster-quarto-tex')
    with open(f'/tmp/{project.name}-material.log', 'w') as log:
        subprocess.run(['quarto', 'render', 'lehrmaterial.qmd'], cwd=folder, env=env,
                       stdout=log, stderr=subprocess.STDOUT, check=True)


def build(number):
    name, chapter, title = BLOCKS[number]
    with tempfile.TemporaryDirectory(prefix=name+'-') as tmp:
        project = Path(tmp)/name; project.mkdir()
        if number in (1, 4):
            unpack('block1_burgwald_projekt.zip', project)
        elif number == 2:
            unpack('burgwald_regionalisierung.zip', project, exclude=('worksheets', 'nachtrag'))
            unpack('burgwald_muster_10km.zip', project,
                   exclude=('01_start.R', 'README_START_HERE.txt', 'lehrmaterial.qmd',
                            'lehrmaterial.html', 'lehrmaterial.pdf', 'lehrmaterial_files'))
            # Retain Nowosad's original exercises and make their example raster paths usable.
            with zipfile.ZipFile(ROOT/'assets/landscape_metrics_2024_original.zip') as z:
                for info in z.infolist():
                    if info.is_dir(): continue
                    rel = Path(*Path(info.filename).parts[1:])
                    if not rel.parts or rel.suffix == '.Rproj': continue
                    p = project/rel if rel.parts[0] == 'exdata' else project/'quellen/nowosad2024'/rel
                    p.parent.mkdir(parents=True, exist_ok=True); p.write_bytes(z.read(info))
        else:
            shutil.copytree(ROOT/'data/block3_lai', project/'data')
        for p in project.glob('*.R'):
            p.unlink()
        for p in project.glob('README*'):
            p.unlink()
        shutil.rmtree(project/'scripts', ignore_errors=True)
        (project/'scripts').mkdir()
        scripts = {1: B1, 2: B1+B2, 3: B3, 4: B1+B4}[number]
        for script in scripts:
            shutil.copyfile(ROOT/'scripts'/script, project/'scripts'/script)
        packages = {1: ['terra', 'sf', 'jsonlite'],
                    2: ['terra', 'sf', 'jsonlite', 'landscapemetrics', 'comat'],
                    3: ['terra', 'sf', 'caret', 'CAST', 'randomForest'],
                    4: ['terra', 'sf', 'jsonlite']}[number]
        optional = {1: ['rstac', 'CDSE'], 2: ['supercells', 'geodata', 'rstac', 'CDSE'],
                    3: [], 4: ['rstac', 'CDSE', 'link2GI']}[number]
        (project/'00_pakete_installieren.R').write_text(
            'pakete <- c('+', '.join('"'+p+'"' for p in packages+optional)+')\n'
            'fehlen <- setdiff(pakete, rownames(installed.packages()))\n'
            'if (length(fehlen)) install.packages(fehlen, repos = "https://cloud.r-project.org")\n')
        (project/f'{name}.Rproj').write_text(
            'Version: 1.0\nRestoreWorkspace: No\nSaveWorkspace: No\nAlwaysSaveHistory: No\n'
            'Encoding: UTF-8\nUseSpacesForTab: Yes\nNumSpacesForTab: 2\n')
        stages = {1: BASE, 2: [p for p in B2 if re.match(r'block2_0[1-5]_', p)],
                  3: [p for p in B3 if re.match(r'block3_0[1-3]_', p)],
                  4: BASE+['block4_01_otb_eingabe_vorbereiten.R']}[number]
        start_file(project/'01_start.R', stages, packages)
        extra = ''
        if number == 2:
            start_file(project/'02_regionalisierung.R',
                       ['block2_06_landschaftsregionen.R', 'block2_07_ndvi_regionen.R'], packages+['supercells'])
            with (project/'02_regionalisierung.R').open('a') as f:
                f.write('ndvi_segmentieren(zentrieren = TRUE)\nndvi_segmentieren(abgrenzung = "start")\nsource("scripts/block2_08_regionen_vergleichen.R")\n')
            start_file(project/'sentinelbasis_neuberechnen.R', BASE, ['terra', 'sf'])
            extra = '''
01_start.R: CORINE-/Sentinel-Muster, Signaturen, Suche und Skalenvergleich.
02_regionalisierung.R: WS04–06 mit supercells; Ergebnisse liegen bereits vor.
sentinelbasis_neuberechnen.R: bei Bedarf die Basis aus Block 1 neu berechnen.
Der Musterteil verwendet CORINE 100 m und Sentinel im 10×10-km-Ausschnitt.
WS04–06 verwenden den kleineren Sentinel-Ausschnitt, CLC5 2018 und Höhenmodell.
Die Eingaben stehen getrennt in data/ und data/muster_10km/.
Die Originalbeispiele von Nowosad liegen in exdata/, ihre Unterlagen in quellen/.
Die Klimavertiefung erfordert eine eigene klima_aoi.gpkg und den dokumentierten
WorldClim-Abruf. Sie wird nicht beim normalen Projektstart ausgeführt.
'''
        elif number == 4:
            start_file(project/'02_otb_ausfuehren.R', ['block4_02_otb_ausfuehren.R'], ['terra', 'link2GI'])
            extra = '''
01_start.R berechnet die Sentinel-Basis und die R-Referenz für WS11.
02_otb_ausfuehren.R benötigt zusätzlich eine separat installierte OTB-Version.
Der Installationsordner wird in R mit OTB_ROOT angegeben. Installation und
Einbindung stehen im aufklappbaren OTB-Abschnitt des HTML-Lehrmaterials.
Für WS10 wird ein zusätzlicher Aufnahmetag selbst abgerufen. Die fünf
bereitgestellten Aufnahmen bleiben die Ausgangsauswahl. Der zusätzliche
6-Band-Ausschnitt wird unter data/sentinel_zusatz/ abgelegt und in
scripts/block4_03_zusatzaufnahme_vergleichen.R eingetragen. Das Skript bildet
die Schnittmenge gültiger Pixel aller drei Termine neu. Der zusätzliche
Abruf und die OTB-Ausführung sind eigene Arbeitsschritte im Lehrmaterial.
'''
        (project/'README.md').write_text(f'''# Block {number} · {title}

ZIP vollständig entpacken und `{name}.Rproj` in RStudio öffnen.
Das Arbeitsverzeichnis ist dann der Projektordner. Alle Skriptpfade beziehen
sich auf diesen Ordner; einzelne Skripte nicht als Arbeitsverzeichnis öffnen.
Fehlende R-Pakete einmal mit `00_pakete_installieren.R` installieren.
`01_start.R` führt die Auswertung mit den mitgelieferten lokalen Daten aus.
Die berechneten Ergebnisse liegen bereits unter `output/`.

Die Lehrmaterialien liegen unter `material/lehrmaterial.html` und als PDF.
Datenquellen und Verarbeitung stehen in den DATENQUELLEN-Dateien unter data/.
Die Skriptnamen bestehen aus Block, Ausführungsreihenfolge und Aufgabe.
Gemeinsame Skripte aus Block 1 sind in Block 2 und 4 ebenfalls enthalten.
{extra}
Kurs: {SITE}
''')
        log_path = Path('/tmp')/f'{name}-ausfuehrung.log'
        with log_path.open('w') as log:
            subprocess.run(['Rscript', '--vanilla', '01_start.R'], cwd=project,
                           stdout=log, stderr=subprocess.STDOUT, check=True)
        material(project, chapter, title)
        target = ROOT/'assets'/f'{name}.zip'; staged = target.with_suffix('.zip.tmp')
        with zipfile.ZipFile(staged, 'w', zipfile.ZIP_DEFLATED) as z:
            for p in sorted(project.rglob('*')):
                if not p.is_file(): continue
                if p.stat().st_size >= LIMIT: raise RuntimeError('Split oversized file: '+str(p))
                info = zipfile.ZipInfo(name+'/'+str(p.relative_to(project)), date_time=(2026, 12, 3, 0, 0, 0))
                info.external_attr = 0o100644 << 16
                z.writestr(info, p.read_bytes(), compress_type=zipfile.ZIP_DEFLATED)
        if staged.stat().st_size >= LIMIT:
            staged.unlink(); raise RuntimeError('Split project before publishing: '+name)
        staged.replace(target)
        print(f'{name}.zip: {target.stat().st_size/1024**2:.2f} MiB; Projekt ausgeführt und Lehrmaterial gerendert.', flush=True)


if __name__ == '__main__':
    import argparse
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--block', type=int, choices=BLOCKS)
    parser.add_argument('--migrate-legacy', action='store_true')
    args = parser.parse_args()
    if args.migrate_legacy:
        for name in ('Archive.zip', 'microclimate_beginner_rproj.zip', 'block1_burgwald_projekt.zip',
                     'burgwald_regionalisierung.zip', 'burgwald_muster_10km.zip'):
            migrate_legacy_archive(ROOT/'assets'/name)
    for number in ([args.block] if args.block else BLOCKS):
        build(number)
