#!/usr/bin/env python3
"""Maintainer: crop public Sentinel COGs using the checked-in STAC selection.
Requires numpy and rasterio. No credentials. Student ZIPs contain local TIFFs.
"""
from pathlib import Path
import concurrent.futures
import json
import math
import numpy as np
import rasterio
from rasterio.warp import reproject, transform_bounds, Resampling
from rasterio.windows import from_bounds

ROOT = Path(__file__).resolve().parents[1]
DATA = ROOT/'data/block1_beispiel'
meta = json.loads((DATA/'gitter.json').read_text())
xmin, ymin, xmax, ymax = meta['bbox']
bounds = (math.floor(xmin/10)*10, math.floor(ymin/10)*10,
          math.ceil(xmax/10)*10, math.ceil(ymax/10)*10)
transform = rasterio.transform.from_origin(bounds[0], bounds[3], 10, 10)
width = round((bounds[2]-bounds[0])/10)
height = round((bounds[3]-bounds[1])/10)
items = json.loads((DATA/'stac_auswahl.json').read_text())['features']
cache = Path('/tmp/block1-public/crops')
cache.mkdir(parents=True, exist_ok=True)


def crop_band(task):
    item, key = task
    local = cache/f"{item['id']}_{key}.npy"
    if local.exists():
        x = np.load(local)
        if x.shape == (height, width):
            return item['id'], key, x
    asset = item['assets'][key]
    with rasterio.Env(GDAL_DISABLE_READDIR_ON_OPEN='EMPTY_DIR',
                      CPL_VSIL_CURL_ALLOWED_EXTENSIONS='.tif',
                      GDAL_HTTP_TIMEOUT='180', GDAL_HTTP_MAX_RETRY='2',
                      AWS_NO_SIGN_REQUEST='YES'):
        with rasterio.open(asset['href']) as src:
            bb = transform_bounds(meta['crs'], src.crs, *bounds)
            window = from_bounds(*bb, src.transform).round_offsets().round_lengths()
            raw = src.read(1, window=window, boundless=True).astype('float32')
            info = asset.get('raster:bands', [{}])[0]
            nodata = info.get('nodata', src.nodata)
            missing = raw == nodata if nodata is not None else ~np.isfinite(raw)
            if key != 'scl':
                scale = info.get('scale', 0.0001)
                # Earth Search records whether BOA offsets have already been applied.
                applied = item['properties'].get('earthsearch:boa_offset_applied')
                if applied is None:
                    raise ValueError('Missing offset provenance: '+item['id'])
                offset = 0 if applied else info.get('offset', 0)
                raw = raw * scale + offset
            raw[missing] = np.nan
            x = np.full((height, width), np.nan, dtype='float32')
            reproject(raw, x, src_transform=src.window_transform(window), src_crs=src.crs,
                      dst_transform=transform, dst_crs=meta['crs'], src_nodata=np.nan,
                      dst_nodata=np.nan, resampling=Resampling.nearest if key == 'scl' else Resampling.bilinear)
    np.save(local, x)
    print('Read', item['id'], key, flush=True)
    return item['id'], key, x


bands = ['blue', 'green', 'red', 'nir', 'scl']
results = {item['id']: {} for item in items}
with concurrent.futures.ThreadPoolExecutor(max_workers=4) as pool:
    for id_, key, array in pool.map(crop_band, [(i, k) for i in items for k in bands]):
        results[id_][key] = array

for item in items:
    b = results[item['id']]
    valid = np.all(np.isfinite(np.stack([b[k] for k in bands])), axis=0)
    valid &= b['scl'] > 0
    data = np.stack([b[k] for k in bands] + [valid.astype('float32')])
    day = item['properties']['datetime'][:10]
    target = DATA/'sentinel'/f's2_{day}.tif'
    with rasterio.open(target, 'w', driver='GTiff', width=width, height=height,
                       count=6, dtype='float32', crs=meta['crs'], transform=transform,
                       nodata=np.nan, compress='deflate', predictor=3) as dst:
        dst.write(data)
        for n, label in enumerate(['B02', 'B03', 'B04', 'B08', 'SCL', 'dataMask'], 1):
            dst.set_band_description(n, label)
        dst.update_tags(source=item['id'], catalog='Earth Search / Element 84',
                        reflectance='scale applied; BOA offset already applied by provider')
    print('Saved', target, flush=True)
