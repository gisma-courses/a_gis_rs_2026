#!/usr/bin/env python3
"""Check all four downloadable RStudio projects and their local dependencies."""
from pathlib import Path
import csv
import io
import re
import zipfile
import posixpath
from html.parser import HTMLParser
from urllib.parse import urlsplit, unquote

ROOT = Path(__file__).resolve().parents[1]
BLOCKS = {
    'block1_daten_vegetation': ['data/aoi.gpkg', 'output/ndvi_reihe.tif'],
    'block2_landschaftsmuster': ['data/muster_10km/corine_2018_100m.tif',
                               'output/muster_10km/corine_skalen_suche.csv',
                               'output/regionenvergleich/250m/fensterpaar.csv', 'exdata/lc_small.tif'],
    'block3_lai': ['data/trainingsites_LAI.gpkg', 'data/sentinel_uniwald.grd',
                  'data/sentinel_uniwald.gri', 'output/lai/cv_fehler.csv', 'output/lai/aoa_vergleich.csv'],
    'block4_veraenderung': ['data/vergleichsflaechen.gpkg', 'output/zeitreihe/differenz_ende_start.tif',
                          'output/otb/eingabe.tif', 'output/otb/referenz_r.tif'],
}
for name, required in BLOCKS.items():
    archive = ROOT/'assets'/f'{name}.zip'
    assert 0 < archive.stat().st_size < 100 * 1024**2, archive
    with zipfile.ZipFile(archive) as z:
        prefix = name+'/'
        files = set(z.namelist())
        for path in [f'{name}.Rproj', '00_pakete_installieren.R', '01_start.R', 'README.md',
                     'material/lehrmaterial.html', 'material/lehrmaterial.pdf', *required]:
            assert prefix+path in files, (name, path)
        assert [f for f in files if f.endswith('.Rproj') and f.count('/') == 1] == [prefix+name+'.Rproj']
        for info in z.infolist():
            assert info.file_size < 100 * 1024**2, info.filename
            assert '..' not in Path(info.filename).parts
            assert 'PRUEFSUMMEN' not in info.filename
            rel = info.filename.removeprefix(prefix)
            if rel.startswith('scripts/') and rel.endswith('.R'):
                assert z.read(info) == (ROOT/rel).read_bytes(), (name, 'stale script', rel)
            if rel.endswith('.R') and (rel.startswith('scripts/') or '/' not in rel):
                text = z.read(info).decode()
                assert '/home/' not in text, (name, 'absolute home path', rel)
                for source in re.findall(r'source\("([^"]+)"\)', text):
                    assert prefix+source in files, (name, rel, source)
        if name == 'block3_lai':
            summary = list(csv.DictReader(io.StringIO(z.read(prefix+'output/lai/datenueberblick.csv').decode())))[0]
            assert int(summary['n_referenzen']) == 67
            for kind in ['zufall', 'raum']:
                predictions = list(csv.DictReader(io.StringIO(z.read(prefix+f'output/lai/cv_vorhersagen_{kind}.csv').decode())))
                assert sorted(int(r['rowIndex']) for r in predictions) == list(range(1, int(summary['n_rf'])+1))
        class Links(HTMLParser):
            def __init__(self):
                super().__init__(); self.local = []
            def handle_starttag(self, tag, attrs):
                for key, value in attrs:
                    if value and (tag, key) in {('a', 'href'), ('img', 'src'), ('script', 'src'), ('link', 'href')}:
                        u = urlsplit(value)
                        if not u.scheme and not u.netloc and u.path:
                            self.local.append(unquote(u.path))
        links = Links()
        links.feed(z.read(prefix+'material/lehrmaterial.html').decode())
        for link in links.local:
            target = posixpath.normpath(prefix+'material/'+link)
            assert target in files, (name, 'missing offline material link', link)
        print(f'PASS: {name}, current scripts, local paths and data; {archive.stat().st_size/1024**2:.2f} MiB')
