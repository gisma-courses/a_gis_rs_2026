#!/usr/bin/env python3
"""Prepare real CORINE raster and Sentinel inputs for the 10-km Nowosad teaching example."""
from pathlib import Path
import json
import time

import argparse
from osgeo import gdal

gdal.UseExceptions()
ROOT = Path(__file__).resolve().parents[1]
DATA = ROOT/'data/muster_10km'
BOUNDS = (481000, 5639000, 491000, 5649000)
DATA.mkdir(exist_ok=True)
(DATA/'sentinel').mkdir(exist_ok=True)


def corine(source):
    source = Path(source)
    path = DATA/'corine_2018_100m.tif'
    dataset = gdal.Warp(str(path), str(source), outputBounds=BOUNDS,
                        dstSRS='EPSG:32632', xRes=100, yRes=100,
                        resampleAlg='near', dstNodata=0,
                        creationOptions=['COMPRESS=DEFLATE'])
    if dataset.RasterXSize != 100 or dataset.RasterYSize != 100:
        raise RuntimeError('Unexpected CORINE grid')
    values = dataset.ReadAsArray()
    if (values == 0).any():
        raise RuntimeError('CORINE does not cover the study area')
    dataset = None
    print('CORINE raster', values.shape, flush=True)
    return dict(product='CORINE Land Cover 2018, V2020_20u1, raster 100 m',
                file=source.name, resampling='nearest neighbour',
                url='https://land.copernicus.eu/en/products/corine-land-cover/clc2018')


def sentinel(items):
    gdal.SetConfigOption('GDAL_DISABLE_READDIR_ON_OPEN', 'EMPTY_DIR')
    gdal.SetConfigOption('CPL_VSIL_CURL_ALLOWED_EXTENSIONS', '.tif')
    gdal.SetConfigOption('GDAL_HTTP_TIMEOUT', '45')
    gdal.SetConfigOption('GDAL_HTTP_MAX_RETRY', '2')
    gdal.SetConfigOption('GDAL_HTTP_MULTIRANGE', 'SERIAL')
    xmin, ymin, xmax, ymax = BOUNDS
    for item in items:
        date = item['properties']['datetime'][:10]
        keys = ['red', 'nir', 'scl']
        if date == '2018-06-29':
            keys += ['blue', 'green']
        for key in keys:
            path = DATA/'sentinel'/f'{date}_{key}.tif'
            if path.exists():
                existing = gdal.Open(str(path))
                expected = 500 if key == 'scl' else 1000
                resolution = 20 if key == 'scl' else 10
                expected_grid = (BOUNDS[0], resolution, 0, BOUNDS[3], 0, -resolution)
                if (existing and existing.RasterXSize == expected and existing.RasterYSize == expected
                        and existing.GetGeoTransform() == expected_grid
                        and existing.GetMetadataItem('SOURCE_ITEM_ID') == item['id']
                        and existing.GetMetadataItem('SOURCE_ASSET_URL') == item['assets'][key]['href']):
                    existing.ReadAsArray()
                    existing = None
                    continue
                raise RuntimeError('Invalid cached crop: '+str(path))
            url = item['assets'][key]['href']
            for attempt in range(3):
                try:
                    staged = path.with_suffix('.partial.tif')
                    dataset = gdal.Translate(str(staged), '/vsicurl/'+url,
                        projWin=[xmin, ymax, xmax, ymin], projWinSRS='EPSG:32632',
                        creationOptions=['COMPRESS=DEFLATE', 'TILED=YES'])
                    # Force a complete read to catch truncated HTTP blocks.
                    array = dataset.ReadAsArray()
                    if array is None or not array.size:
                        raise RuntimeError('Empty Sentinel crop')
                    dataset.SetMetadataItem('SOURCE_ITEM_ID', item['id'])
                    dataset.SetMetadataItem('SOURCE_ASSET_URL', url)
                    dataset = None
                    staged.replace(path)
                    print('Sentinel', path.name, array.shape, flush=True)
                    break
                except Exception:
                    if staged.exists():
                        staged.unlink()
                    gdal.VSICurlClearCache()
                    if attempt == 2:
                        raise
                    time.sleep(2)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--corine-raster", required=True, type=Path)
    default_selection = DATA/'stac_auswahl.json'
    if not default_selection.exists():
        default_selection = ROOT/'data/block1_beispiel/stac_auswahl.json'
    parser.add_argument("--auswahl", type=Path, default=default_selection)
    args = parser.parse_args()
    clc = corine(args.corine_raster)
    selection = json.loads(args.auswahl.read_text())
    sentinel(selection['features'])
    (DATA/'stac_auswahl.json').write_text(json.dumps(selection, indent=2))
    metadata = dict(bounds=list(BOUNDS), crs='EPSG:32632', resolution=10,
                    clc=clc, dates=[i['properties']['datetime'][:10] for i in selection['features']])
    (DATA/'herkunft.json').write_text(json.dumps(metadata, indent=2))
    print('Prepared', DATA, flush=True)


if __name__ == '__main__':
    main()
