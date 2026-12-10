#!/usr/bin/env python3
"""Check course navigation, nonempty worksheets and generated download contents."""
from pathlib import Path
import re
import zipfile
import sys
import subprocess
import yaml

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT/'tools'))
from course_sources import read_source

errors = []
# GitHub's regular Git limit is 100 MiB. Keep every publishable file below it.
paths = subprocess.check_output(
    ['git', 'ls-files', '-z', '--cached', '--others', '--exclude-standard'], cwd=ROOT
).decode().split('\0')
for name in set(paths) - {''}:
    path = ROOT/name
    if path.is_file() and path.stat().st_size >= 100 * 1024**2:
        errors.append(f'{name}: reaches GitHub file limit, split the data package')
source_files = [ROOT/'index.qmd', *ROOT.glob('pages/**/*.qmd'), *ROOT.glob('slides/*.qmd')]
for path in source_files:
    text = path.read_text()
    for include in re.findall(r'\{\{< include ([^\s>]+) >\}\}', text):
        if not (path.parent/include).is_file():
            errors.append(f'{path}: missing include {include}')
    for number, line in enumerate(text.splitlines(), 1):
        for link in re.findall(r'\]\(([^)]+)\)', line):
            target = link.split('#')[0].split('?')[0]
            if target and not re.match(r'\w+://|mailto:', target):
                if not (path.parent/target).exists():
                    errors.append(f'{path.relative_to(ROOT)}:{number}: missing {target}')
    if 'Ersetze den Abschnitt' in text or 'Die SuS' in text:
        errors.append(f'{path}: editorial residue')
config = (ROOT/'_quarto.yml').read_text()
navigation = yaml.safe_load(config)['website']['sidebar'][0]['contents']
sections = [item for item in navigation if 'section' in item]
if len(sections) != 3:
    errors.append('Course navigation must contain three blocks')
lessons = {}
for section in sections:
    for item in section['contents']:
        number = re.match(r'^(\d+)\s*·', item.get('text', ''))
        if number:
            key = int(number[1])
            if key in lessons:
                errors.append(f'Duplicate session {key} in navigation')
            lessons[key] = item['href']
if set(lessons) != set(range(1, 11)):
    errors.append('Course navigation must contain sessions 1–10 exactly once')
for number, name in lessons.items():
    p = ROOT/name
    if not p.is_file() or not read_source(p).split('---', 2)[2].strip():
        errors.append(f'Session {number}: missing or empty worksheet {name}')
for number, slug in {7: 'klassifikation', 8: 'gueltigkeit',
                     9: 'veraenderung', 10: 'transfer'}.items():
    if lessons.get(number) != f'pages/ws/wald-{number:02}-{slug}.qmd':
        errors.append(f'Session {number}: navigation points to an obsolete lesson')
if not any(item.get('href') == 'pages/kapitel/wald-konzepte.qmd'
           for section in sections for item in section['contents']):
    errors.append('Missing conceptual introduction before the classification lessons')
for target in re.findall(r'href: (\S+)', config):
    if not (ROOT/target.split('#')[0]).exists():
        errors.append(f'_quarto.yml: missing {target}')
for archive in ['assets/Archive.zip', 'assets/sentinel_ws02.zip']:
    with zipfile.ZipFile(ROOT/archive) as z:
        for name in z.namelist():
            if name.startswith(('scripts/', 'pages/')) and (ROOT/name).is_file():
                expected = read_source(ROOT/name).encode() if name.endswith('.qmd') else (ROOT/name).read_bytes()
                if z.read(name) != expected:
                    errors.append(f'{archive}: stale {name}')
for p in (ROOT/'assets/advanced_gi_kursueberblick/worksheets').glob('*.qmd'):
    if p.read_text() != read_source(ROOT/'pages/ws'/p.name):
        errors.append(f'{p}: stale source mirror')
if errors:
    raise SystemExit('\n'.join(errors))
# The local fallback contains the original teaching project and example data.
original = ROOT/'assets/landscape_metrics_2024_original.zip'
with zipfile.ZipFile(original) as z:
    for name in ('eon2024-exercises.Rproj', 'exdata/lc_small.tif', 'exdata/r1.tif', 'exdata/r9.tif'):
        if 'eon2024-exercises-main/'+name not in z.namelist():
            raise SystemExit('Incomplete original project: '+name)
for archive, project, additions in [
    ('block1_burgwald_projekt.zip', 'block1_burgwald', {}),
    ('burgwald_regionalisierung.zip', 'burgwald_regionalisierung', {
        '02_regionalisierung.R': None,
        'data/clc5_2018.gpkg': None,
        'data/hoehe_30m.tif': None,
        'nachtrag/landscape_metrics_2024_original.zip': original,
        'worksheets/ws-04-nachtrag.md': None,
        'worksheets/ws-04.md': None,
        'worksheets/ws-05.md': None,
        'worksheets/ws-06.md': None,
        'scripts/block2_07_ndvi_regionen.R': ROOT/'scripts/block2_07_ndvi_regionen.R',
        'scripts/block2_06_landschaftsregionen.R': ROOT/'scripts/block2_06_landschaftsregionen.R',
        'scripts/block2_08_regionen_vergleichen.R': ROOT/'scripts/block2_08_regionen_vergleichen.R',
        'output/regionenvergleich/250m/fenster_wald.gpkg': None,
        'output/regionenvergleich/250m/abgrenzungen.csv': None,
    }),
]:
    with zipfile.ZipFile(ROOT/'assets'/archive) as z:
        expected = {f'{project}.Rproj': None, '01_start.R': None,
                    'scripts/block1_03_sentinel_earth_search.R': ROOT/'scripts/block1_03_sentinel_earth_search.R',
                    'output/ndvi_reihe.tif': None, **additions}
        for name, source in expected.items():
            path = f'{project}/{name}'
            if path not in z.namelist() or (source and z.read(path) != source.read_bytes()):
                raise SystemExit(f'{archive}: missing or stale {path}')
print('PASS: local links, three blocks, ten sessions, conceptual introduction and download sources')

with zipfile.ZipFile(ROOT/'assets/burgwald_muster_10km.zip') as z:
    import csv
    import io
    prefix = 'burgwald_muster_10km/'
    for name in ('burgwald_muster_10km.Rproj', '01_start.R', 'lehrmaterial.html',
                 'lehrmaterial.pdf', 'data/muster_10km/corine_2018_100m.tif'):
        if prefix+name not in z.namelist():
            raise SystemExit('Incomplete 10-km teaching project: '+name)
    for name in ('scripts/block2_01_muster_und_ndvi.R', 'scripts/block2_02_corine_signaturen.R',
                 'scripts/block2_03_corine_mustersuche.R', 'scripts/block2_hilfsfunktionen.R',
                 'scripts/block2_04_klassen_und_nachbarschaften.R',
                 'scripts/block2_05_skalen_vergleichen.R',
                 'tools/prepare_muster_10km.py'):
        if z.read(prefix+name) != (ROOT/name).read_bytes():
            raise SystemExit('Stale 10-km project source: '+name)
    rows = list(csv.DictReader(io.StringIO(z.read(prefix+'output/muster_10km/szenen_kennwerte.csv').decode())))
    if len(rows) != 100 or any(int(r['n_clc']) != 100 or int(r['n_sentinel']) != 10000 for r in rows):
        raise SystemExit('Unexpected raster support in the 100 teaching scenes')
    examples = list(csv.DictReader(io.StringIO(z.read(prefix+'output/muster_10km/beispielszenen.csv').decode())))
    if [int(r['szene_id']) for r in examples] != [18, 25, 49, 65, 74, 100]:
        raise SystemExit('Unexpected seeded scene selection')
    from collections import defaultdict
    signatures = list(csv.DictReader(io.StringIO(z.read(prefix+'output/muster_10km/corine_signaturen.csv').decode())))
    by_scene = defaultdict(list)
    for row in signatures:
        by_scene[int(row['szene_id'])].append(row)
    codes = [112, 211, 231, 311, 312, 313, 324]
    expected_pairs = [(a, b) for b in codes for a in codes if a <= b]
    if set(by_scene) != set(range(1, 101)):
        raise SystemExit('Incomplete CORINE scene signatures')
    for scene, values in by_scene.items():
        if [(int(r['klasse_a']), int(r['klasse_b'])) for r in values] != expected_pairs:
            raise SystemExit(f'Scene {scene}: inconsistent signature components')
        if sum(float(r['anzahl_paare']) for r in values) != 180:
            raise SystemExit(f'Scene {scene}: incorrect adjacency pair count')
        if abs(sum(float(r['anteil']) for r in values) - 1) > 1e-10:
            raise SystemExit(f'Scene {scene}: signature is not normalized')
    for scene, count in [(25, 11), (65, 29)]:
        row = next(r for r in by_scene[scene] if (int(r['klasse_a']), int(r['klasse_b'])) == (311, 312))
        if int(row['anzahl_paare']) != count:
            raise SystemExit(f'Scene {scene}: teaching example differs from its data')
    search = list(csv.DictReader(io.StringIO(z.read(prefix+'output/muster_10km/corine_js_suche.csv').decode())))
    if len(search) != 100 or int(search[0]['szene_id']) != 18 or int(search[1]['szene_id']) != 8:
        raise SystemExit('Unexpected CORINE JS reference or nearest scene')
    for row in search:
        divergence, distance = float(row['js_divergenz']), float(row['js_distanz'])
        if not (0 <= distance <= 1+1e-12) or abs(divergence-distance**2) > 1e-12:
            raise SystemExit('CORINE JS divergence/distance mismatch')
    selected = list(csv.DictReader(io.StringIO(z.read(prefix+'output/muster_10km/corine_js_beispiele.csv').decode())))
    if [int(r['szene_id']) for r in selected] != [18, 8, 14]:
        raise SystemExit('Unexpected reference, nearest scene or smallest maximum-distance scene')
    pair = list(csv.DictReader(io.StringIO(z.read(prefix+'output/muster_10km/corine_komposition_paar.csv').decode())))[0]
    if (int(pair['szene_a']), int(pair['szene_b'])) != (46, 48) or float(pair['d_klassen']) != 0:
        raise SystemExit('Unexpected matched composition pair')
    if abs(float(pair['d_nachbarschaft']) - 0.0246287205220338) > 1e-12:
        raise SystemExit('Matched composition pair lost its neighbourhood difference')
    scales = list(csv.DictReader(io.StringIO(z.read(prefix+'output/muster_10km/corine_skalen_suche.csv').decode())))
    if len(scales) != 108:
        raise SystemExit('Expected 108 complete scale windows')
    scale_ids = []
    for width, cells, pairs in [(1, 100, 180), (2, 400, 760), (5, 2500, 4900)]:
        selected = [r for r in scales if float(r['breite_km']) == width]
        scale_ids.append({int(r['szene_id']) for r in selected})
        if len(selected) != 36 or sorted(int(r['rang']) for r in selected) != list(range(36)):
            raise SystemExit('Inconsistent scale comparison pool or ranks')
        for r in selected:
            if int(r['referenz_id']) != 25 or int(r['n_clc']) != cells or int(r['n_paare']) != pairs:
                raise SystemExit('Inconsistent scale reference or raster support')
            if not (0 <= float(r['ueberlappung_referenz']) <= 1):
                raise SystemExit('Invalid overlap fraction')
        adjacent = next(r for r in selected if int(r['szene_id']) == 24)
        if float(adjacent['ueberlappung_referenz']) != {1: 0, 2: 0.5, 5: 0.8}[width]:
            raise SystemExit('Adjacent-window overlap differs from teaching example')
        disjoint = next(r for r in selected if int(r['szene_id']) == 74)
        if float(disjoint['ueberlappung_referenz']) != 0:
            raise SystemExit('Disjoint scale example overlaps the reference')
    if not (scale_ids[0] == scale_ids[1] == scale_ids[2]):
        raise SystemExit('Scale comparisons use different scene centers')
    geometry = list(csv.DictReader(io.StringIO(z.read(prefix+'output/muster_10km/corine_skalen_fenster.csv').decode())))
    for r in geometry:
        half = float(r['breite_km']) * 500
        if (float(r['xmin']) != float(r['x_m']) - half or float(r['xmax']) != float(r['x_m']) + half
                or float(r['ymin']) != float(r['y_m']) - half or float(r['ymax']) != float(r['y_m']) + half
                or float(r['xmin']) < 481000 or float(r['xmax']) > 491000
                or float(r['ymin']) < 5639000 or float(r['ymax']) > 5649000):
            raise SystemExit('Scale window is clipped or has a changing center')
print('PASS: 10-km project, complete source files, raster support and random sample')
print('PASS: 100 CORINE signatures, shared class pairs, pair counts and normalization')
print('PASS: CORINE JS search, reference and divergence/distance convention')
print('PASS: 108 scale windows, fixed centers, raster support and overlap interpretation')

# Run after `quarto render`: check actual output URLs and resource copies.
if __name__ == '__main__':
    import argparse
    from html.parser import HTMLParser
    from urllib.parse import unquote, urlsplit

    parser = argparse.ArgumentParser()
    parser.add_argument('--site', type=Path)
    args = parser.parse_args()
    if args.site:
        site = args.site.resolve()

        class Links(HTMLParser):
            def __init__(self):
                super().__init__()
                self.targets = []

            def handle_starttag(self, tag, attrs):
                for key, value in attrs:
                    if value and (tag, key) in {('a', 'href'), ('img', 'src'),
                                               ('script', 'src'), ('link', 'href')}:
                        self.targets.append(value)

        errors = []
        pages = [site/'index.html', *site.glob('pages/**/*.html'), *site.glob('slides/*.html')]
        for path in pages:
            links = Links()
            links.feed(path.read_text())
            for link in links.targets:
                u = urlsplit(link)
                if u.scheme or u.netloc or not u.path:
                    continue
                target = site/unquote(u.path).lstrip('/') if u.path.startswith('/') else path.parent/unquote(u.path)
                if not target.exists():
                    errors.append(f'{path.relative_to(site)}: missing {link}')
        for p in (ROOT/'scripts').glob('*.R'):
            target = site/'scripts'/p.name
            if not target.exists() or target.read_bytes() != p.read_bytes():
                errors.append(f'{target}: missing or stale script download')
        for name in ('Archive.zip', 'landscape_metrics_2024_original.zip',
                     'block1_burgwald_projekt.zip', 'burgwald_regionalisierung.zip',
                     'burgwald_muster_10km.zip'):
            if (site/'assets'/name).read_bytes() != (ROOT/'assets'/name).read_bytes():
                errors.append(f'{name}: stale site resource')
        if errors:
            raise SystemExit('\n'.join(errors))
        print(f'PASS: {len(pages)} rendered pages, output URLs and script/ZIP downloads')
