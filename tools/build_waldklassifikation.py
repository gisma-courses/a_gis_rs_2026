#!/usr/bin/env python3
"""Package the runnable forest classification, its model checks and transfer maps."""
from pathlib import Path
import argparse
import tempfile
import zipfile

ROOT = Path(__file__).resolve().parents[1]
SCRIPTS = (
    'block3_00_walddaten_abrufen.R', 'block3_01_waldmodell_trainieren.R',
    'block3_02_waldmodell_uebertragen.R', 'block3_03_burgwald_referenzen_pruefen.R',
    'block3_wald_hilfsfunktionen.R',
)
DATA = (
    'sentinel_uniwald.grd', 'sentinel_uniwald.gri', 'trainingsites_LUC.gpkg',
    'aoi_burgwald.gpkg', 'auswahl_burgwald.csv', 'vergleichsflaechen.gpkg',
    'uniwald_praediktoren.tif', 'uniwald_praediktoren.tif.rds', 'uniwald_qualitaet.tif',
    'burgwald_praediktoren.tif', 'burgwald_praediktoren.tif.rds', 'burgwald_qualitaet.tif',
    'waldaufnahmen.csv',
)


def build(project):
    files = {'data/'+name: (project/'data'/name).read_bytes() for name in DATA}
    for name in ('ML_AOA.qmd', 'LIZENZ_EON2026.txt', 'waldklassifikation.Rproj'):
        files[name] = (project/name).read_bytes()
    for script in SCRIPTS:
        files['scripts/'+script] = (ROOT/'scripts'/script).read_bytes()
    lesson = (ROOT/'pages/kapitel/_wald_08.qmd').read_text()
    analysis = lesson.split('## Was die Modellübernahme im Burgwald ergibt\n', 1)[1]
    analysis = analysis.split('\n## AOA und LPD', 1)[0]
    files['AUSWERTUNG_BURGWALD.md'] = ('# Modellübernahme im Burgwald\n'+analysis).encode()
    for p in (project/'output').rglob('*'):
        if p.is_file() and 'referenzpruefung' not in p.parts:
            files[str(p.relative_to(project))] = p.read_bytes()
    files['00_pakete_installieren.R'] = (
        'pakete <- c("terra", "sf", "caret", "randomForest", "CAST", "CDSE")\n'
        'fehlen <- setdiff(pakete, rownames(installed.packages()))\n'
        'if (length(fehlen)) install.packages(fehlen, repos = "https://cloud.r-project.org")\n'
    ).encode()
    files['01_start.R'] = (
        'source("scripts/block3_01_waldmodell_trainieren.R")\n'
        'source("scripts/block3_02_waldmodell_uebertragen.R")\n'
    ).encode()
    files['README.md'] = '''# Universitätswald: Modell und Güteprüfung · Burgwald: Anwendung

ZIP vollständig entpacken und waldklassifikation.Rproj öffnen.
Fehlende Pakete mit 00_pakete_installieren.R installieren.
01_start.R führt Training, Güteprüfung und Burgwald-Übertragung aus.
Die Eingaben und berechneten Ergebnisse liegen bereits lokal vor.

Sitzung 7: scripts/block3_01_waldmodell_trainieren.R
Das Modell wird zusammen mit Konfusionsmatrizen, Klassengüte und räumlich
zugeordneten Testfehlern gespeichert. Punkte desselben Referenzpolygons
bleiben in der polygonweisen Prüfung im selben Testteil.

Sitzung 8: scripts/block3_02_waldmodell_uebertragen.R
Verwendet dasselbe Modell im Burgwald und speichert Klassenkarte, DI, AOA,
LPD, geografische Entfernungen und Vorlagen für zusätzliche Referenzen.
Die Ausgaben stehen unter output/waldmodell/ und output/burgwald/.

Unabhängige Burgwald-Referenzen werden selbst beschriftet. Dazu eine Kopie
von output/burgwald/testpunkte_vorlage.gpkg als data/burgwald_referenzen.gpkg
speichern und Type, rolle, referenzquelle und referenzdatum eintragen.
scripts/block3_03_burgwald_referenzen_pruefen.R wertet nur rolle = test aus.
Die gezielt ausgewählten Trainingsvorschläge bleiben von diesem Test getrennt.

Beide Modell-Eingaben sind Sentinel-2 L2A in Reflexionseinheiten:
Universitätswald 10.05.2017, Burgwald 29.06.2018. Herkunft, Einheit und
Dateiprüfsummen stehen in data/waldaufnahmen.csv. Für einen erneuten Abruf
mit scripts/block3_00_walddaten_abrufen.R werden CDSE_ID und CDSE_SECRET
benötigt. Vor Änderungen an Terminen oder Gebiet eine Projektkopie anlegen.

Hanna Meyers unveränderte Originalübung ML_AOA.qmd und ihre ursprünglichen
Universitätswald-Daten bleiben zur fachlichen Einordnung enthalten. Die
Kursskripte verwenden die separat abgerufenen L2A-Eingaben. Case study 2
der Originalübung behandelt LAI; dessen Referenzen gehören nicht zu diesem Paket.
Quelle: https://github.com/earth-observation-network/EON2026/tree/main/block4_machineLearning
Die Quelllizenz ist als LIZENZ_EON2026.txt beigefügt.

Arbeitsaufträge:
https://gisma-courses.github.io/a_gis_rs_2026/pages/ws/wald-07-klassifikation.html
https://gisma-courses.github.io/a_gis_rs_2026/pages/ws/wald-08-gueltigkeit.html
'''.encode()
    archive = ROOT/'assets/waldklassifikation_daten.zip'
    with zipfile.ZipFile(archive, 'w', compression=zipfile.ZIP_DEFLATED) as z:
        for name, data in sorted(files.items()):
            info = zipfile.ZipInfo('waldklassifikation/'+name, date_time=(2026, 1, 1, 0, 0, 0))
            info.external_attr = 0o100644 << 16
            z.writestr(info, data, compress_type=zipfile.ZIP_DEFLATED)
    figures = ROOT/'assets/waldklassifikation'
    figures.mkdir(exist_ok=True)
    for source, target in (
        ('waldmodell/polygone/konfusionsmatrix.png', 'konfusionsmatrix.png'),
        ('burgwald/burgwald_klassen.png', 'burgwald_klassen.png'),
        ('burgwald/burgwald_aoa_di_lpd.png', 'burgwald_aoa_di_lpd.png'),
        ('burgwald/burgwald_rgb_diskussion.png', 'burgwald_rgb_diskussion.png'),
        ('burgwald/geodist.png', 'geodist.png'),
    ):
        (figures/target).write_bytes((project/'output'/source).read_bytes())
    print(f'Klassifikationsprojekt und Abbildungen: {archive.stat().st_size/1024**2:.2f} MiB')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--project-dir', type=Path)
    args = parser.parse_args()
    if args.project_dir:
        build(args.project_dir)
    else:
        with tempfile.TemporaryDirectory(prefix='waldklassifikation-') as tmp:
            with zipfile.ZipFile(ROOT/'assets/waldklassifikation_daten.zip') as z:
                z.extractall(tmp)
            build(Path(tmp)/'waldklassifikation')
