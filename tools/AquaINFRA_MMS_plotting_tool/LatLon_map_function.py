"""
AquaINFRA Marine Modeling System snapshot plotting utility.

Usage
-----
>>> plot_MarineModeling_snapshot(
...     filepath="outputs/V.20240101.nc",
...     var="V",
...     plot_time="20240102-12:00:00",
...     plot_depth=-2,
...     modelname="MITgcm",
...     clim=(-0.5, 0.5),
...     bbox=(0, 5, 39, 43),
... )
"""
from __future__ import annotations

import os
import re
import warnings
from datetime import datetime

import cartopy.crs as ccrs
import cartopy.feature as cfeature
from cartopy.mpl.gridliner import LATITUDE_FORMATTER, LONGITUDE_FORMATTER

import cmocean.cm as cmo

import matplotlib.pyplot as plt
import matplotlib.ticker as mticker

from netCDF4 import Dataset

import numpy as np

import pandas as pd


# -----------------------------------------------------------------------------
# Variable metadata
# -----------------------------------------------------------------------------
VAR_META = {
    'T':         ('Temperature',         'ºC',  cmo.thermal),
    'S':         ('Salinity',            'psu', cmo.haline),
    'U':         ('Zonal Velocity',      'm/s', cmo.delta),
    'V':         ('Meridional Velocity', 'm/s', cmo.delta),
    'W':         ('Vertical velocity',   'm/s', cmo.delta),
    'Eta':       ('Sea surface height',  'm',   cmo.delta),
    'horiz_vel': ('Horizontal velocity', 'm/s', cmo.speed),
}

VAR_ALIASES = {
    't': 'T', 'temp': 'T', 'temperature': 'T',
    's': 'S', 'sal': 'S', 'salinity': 'S',
    'u': 'U', 'uvel': 'U', 'zonal velocity': 'U', 'zonal_velocity': 'U',
    'v': 'V', 'vvel': 'V', 'meridional velocity': 'V',
    'meridional_velocity': 'V',
    'w': 'W', 'wvel': 'W', 'vertical velocity': 'W', 'vertical_velocity': 'W',
    'eta': 'Eta', 'ssh': 'Eta', 'sea surface height': 'Eta',
    'sea_surface_height': 'Eta',
    'horiz_vel': 'horiz_vel', 'horizontal velocity': 'horiz_vel',
    'horizontal_velocity': 'horiz_vel', 'vel': 'horiz_vel',
    'speed': 'horiz_vel',
}


def _normalize_var(var):
    key = str(var).strip().lower()
    if key not in VAR_ALIASES:
        raise ValueError(
            f"Unknown variable {var!r}. Valid values: "
            f"{sorted(set(VAR_ALIASES.values()))}"
        )
    return VAR_ALIASES[key]


# -----------------------------------------------------------------------------
# Parsing helpers
# -----------------------------------------------------------------------------
def _parse_plot_time(s):
    if isinstance(s, datetime):
        return s
    formats = (
        '%Y%m%d-%H:%M:%S', '%Y%m%d-%H:%M', '%Y%m%d-%H', '%Y%m%d',
        '%Y-%m-%d %H:%M:%S', '%Y-%m-%d %H:%M', '%Y-%m-%dT%H:%M:%S',
    )
    for fmt in formats:
        try:
            return datetime.strptime(s, fmt)
        except ValueError:
            pass
    raise ValueError(f"Could not parse plot_time {s!r}")


def _resolve_start_date(ds):
    """Return the model epoch from the file's CF time.units attribute.

    Raises ValueError if the attribute is missing or unparseable — there is
    no override or filename fallback: the file is the single source of truth.
    """
    if 'time' not in ds.variables:
        raise ValueError(
            "Cannot determine the start date: the file has no 'time' variable."
        )
    time_var = ds.variables['time']
    if 'units' not in time_var.ncattrs():
        raise ValueError(
            "Cannot determine the start date: the 'time' variable has no "
            "'units' attribute (CF-convention 'seconds since YYYY-MM-DD …')."
        )
    units = time_var.units
    m = re.search(
        r'since\s+(\d{4})-(\d{1,2})-(\d{1,2})'
        r'(?:[ T](\d{1,2}):(\d{1,2})(?::(\d{1,2}))?)?',
        units,
    )
    if not m:
        raise ValueError(
            f"Cannot parse a start date from time.units={units!r}. "
            f"Expected CF format: 'seconds since YYYY-MM-DD[ HH:MM[:SS]]'."
        )
    y, mo, d, h, mi, s = m.groups()
    try:
        return datetime(int(y), int(mo), int(d),
                        int(h or 0), int(mi or 0), int(s or 0))
    except ValueError as exc:
        raise ValueError(
            f"Invalid date components in time.units={units!r}: {exc}"
        ) from exc


def _to_nan_array(data):
    """Masked array → float ndarray with NaN at masked positions."""
    if isinstance(data, np.ma.MaskedArray):
        return data.astype(float).filled(np.nan)
    return np.asarray(data, dtype=float)


# -----------------------------------------------------------------------------
# Validation
# -----------------------------------------------------------------------------
def _validate_lat_lon(lat, lon):
    if lat.ndim != 1 or lon.ndim != 1:
        raise ValueError("Only 1-D lat/lon arrays are supported.")
    if not (np.all(np.isfinite(lat)) and np.all(np.isfinite(lon))):
        raise ValueError("lat/lon contain non-finite values.")
    if lat.min() < -90 or lat.max() > 90:
        raise ValueError(f"lat out of range: min={lat.min()}, max={lat.max()}")
    if lon.min() < -360 or lon.max() > 360:
        raise ValueError(f"lon out of range: min={lon.min()}, max={lon.max()}")


def _validate_dims(data_var, name, lat, lon, has_depth):
    dims = data_var.dimensions
    for d in ('time', 'lat', 'lon'):
        if d not in dims:
            raise ValueError(
                f"Variable {name!r} missing dim {d!r}. Dims={dims}")
    if has_depth and 'depth' not in dims:
        raise ValueError(f"Variable {name!r} missing 'depth' dim. Dims={dims}")
    if not has_depth and 'depth' in dims:
        # 2-D variable stored with a singleton depth axis (common for Eta).
        # Accept only if that axis has length 1; otherwise something is wrong.
        n_depth = data_var.shape[dims.index('depth')]
        if n_depth != 1:
            raise ValueError(
                f"Variable {name!r} has a 'depth' dim of length {n_depth}; "
                f"expected 1 for a 2-D variable. Dims={dims}"
            )

    n_lat = data_var.shape[dims.index('lat')]
    n_lon = data_var.shape[dims.index('lon')]
    if n_lat != len(lat):
        raise ValueError(
            f"Variable {name!r} has {n_lat} latitudes but lat array "
            f"has {len(lat)}."
        )
    if n_lon != len(lon):
        raise ValueError(
            f"Variable {name!r} has {n_lon} longitudes but lon array "
            f"has {len(lon)}."
        )


def _validate_bbox(bbox, lon, lat):
    lon0, lon1 = float(np.min(lon)), float(np.max(lon))
    lat0, lat1 = float(np.min(lat)), float(np.max(lat))
    if bbox is None:
        return [lon0, lon1, lat0, lat1]
    if len(bbox) != 4:
        raise ValueError("bbox must be (lon_min, lon_max, lat_min, lat_max)")
    lon_min, lon_max, lat_min, lat_max = map(float, bbox)
    if lon_min >= lon_max or lat_min >= lat_max:
        raise ValueError(f"Invalid bbox order: {bbox}")
    eps = 1e-6
    if (lon_min < lon0 - eps or lon_max > lon1 + eps or
            lat_min < lat0 - eps or lat_max > lat1 + eps):
        raise ValueError(
            f"bbox {bbox} outside data extent "
            f"lon:[{lon0}, {lon1}], lat:[{lat0}, {lat1}]"
        )
    return [lon_min, lon_max, lat_min, lat_max]


def _resolve_filepaths(var, filepath, filepath_v):
    if var == 'horiz_vel':
        if filepath_v is not None:
            u_path, v_path = filepath, filepath_v
        elif isinstance(filepath, (tuple, list)) and len(filepath) == 2:
            u_path, v_path = filepath
        else:
            raise ValueError(
                "For 'horiz_vel' pass filepath=(u_file, v_file) "
                "or filepath + filepath_v."
            )
    else:
        u_path, v_path = filepath, None
    for p in (u_path, v_path):
        if p is not None and not os.path.isfile(p):
            raise FileNotFoundError(f"File not found: {p}")
    return u_path, v_path


def _slugify(name):
    """Filesystem-safe token: spaces/punctuation → '_', collapse repeats."""
    s = re.sub(r'[^A-Za-z0-9.\-]+', '_', str(name).strip())
    return s.strip('_') or 'model'


# -----------------------------------------------------------------------------
# Main public function
# -----------------------------------------------------------------------------
def plot_MarineModeling_snapshot(
    filepath,
    var,
    plot_time,
    plot_depth,
    modelname,
    *,
    filepath_v=None,
    clim=None,
    bbox=None,
    output_dir='.',
    output_format='png',
    dpi=300,
    arrows_subsample=5,  # stride: every n-th grid point gets an arrow
    arrows_scale=None,  # None -> matplotlib autoscale
    arrows_units=None,  # Only used when arrows_scale is set
    show=False,
):
    """
    Plot and save a AquaINFRA Marine Modeling System snapshot.

    Parameters
    ----------
    filepath : str or (str, str)
        NetCDF file. For ``var='horiz_vel'`` either ``(u_file, v_file)``
        or the U file with ``filepath_v``.
    var : str
        Short name (T, S, U, V, W, Eta, horiz_vel) or long name
        (Temperature, Salinity, ...).
    plot_time : str or datetime
        Snapshot time, e.g. ``'20240102-12:00:00'``.
    plot_depth : float or None
        Depth in metres (sign ignored, closest model level picked).
        ``None`` for ``var='Eta'``.
    modelname : str
        Name used in titles and saved filename.
    filepath_v : str, optional
        V file (only for horiz_vel).
    clim : (float, float), optional
        Color limits. Default: auto from data.
    bbox : (lon_min, lon_max, lat_min, lat_max), optional
        Region to plot. Default: full data extent. Must be inside it.
    output_dir : str
        Output directory (created if missing).
    output_format : str
        Image format (png, jpg, pdf, ...).
    dpi : int
        Output resolution.
    arrows_subsample : int
        Quiver subsampling stride (horiz_vel only).
    arrows_scale : float, optional
        Arrow length scale passed to ``ax.quiver``. ``None`` (default)
        lets matplotlib choose arrow lengths automatically from the data
        magnitude and axes size. Only used for ``var='horiz_vel'``.
    arrows_units : {'width', 'height', 'dots', 'inches', 'x', 'y', 'xy'},
        optional
        Units for ``arrows_scale``. Ignored when ``arrows_scale`` is
        ``None``. When ``arrows_scale`` is set but ``arrows_units`` is
        not, defaults to ``'width'`` (matplotlib's own default). Only
        used for ``var='horiz_vel'``.
    show : bool
        Also display the figure.

    Returns
    -------
    str
        Path to the saved figure.
    """
    # --- normalize ----------------------------------------------------------
    var = _normalize_var(var)
    var_display, var_units, cmap_var = VAR_META[var]
    is_eta = (var == 'Eta')
    is_hvel = (var == 'horiz_vel')

    if not is_eta and plot_depth is None:
        raise ValueError(f"plot_depth is required for variable {var!r}.")
    if is_eta and plot_depth is not None:
        print(f"[info] 'Eta' is 2-D; ignoring plot_depth={plot_depth}.")

    u_path, v_path = _resolve_filepaths(var, filepath, filepath_v)
    os.makedirs(output_dir, exist_ok=True)

    ds_u = Dataset(u_path, 'r')
    ds_v = Dataset(v_path, 'r') if v_path else None

    try:
        # --- coordinates ----------------------------------------------------
        lat = np.asarray(ds_u.variables['lat'][:])
        lon = np.asarray(ds_u.variables['lon'][:])
        _validate_lat_lon(lat, lon)

        # --- variable & dims ------------------------------------------------
        var_nc = 'U' if is_hvel else var
        if var_nc not in ds_u.variables:
            raise KeyError(
                f"Variable {var_nc!r} not in {u_path}. "
                f"Available: {list(ds_u.variables)}"
            )
        _validate_dims(ds_u.variables[var_nc], var_nc, lat, lon,
                       has_depth=not is_eta)

        if is_hvel:
            if 'V' not in ds_v.variables:
                raise KeyError(f"Variable 'V' not in {v_path}.")
            lat_v = np.asarray(ds_v.variables['lat'][:])
            lon_v = np.asarray(ds_v.variables['lon'][:])
            if not (np.array_equal(lat, lat_v) and np.array_equal(lon, lon_v)):
                raise ValueError(
                    "U and V files have different lat/lon grids; staggered "
                    "grids are not handled here."
                )
            _validate_dims(ds_v.variables['V'], 'V', lat_v, lon_v,
                           has_depth=True)
            if ds_u.variables['U'].shape != ds_v.variables['V'].shape:
                raise ValueError(
                    f"U {ds_u.variables['U'].shape} and V "
                    f"{ds_v.variables['V'].shape} shapes differ."
                )

        # --- time -----------------------------------------------------------
        time_arr = np.asarray(ds_u.variables['time'][:])
        start_dt = _resolve_start_date(ds_u)
        pd_time = pd.to_datetime(time_arr, unit='s', origin=start_dt)
        plot_dt = _parse_plot_time(plot_time)

        matches = np.nonzero(pd_time == plot_dt)[0]
        if len(matches) == 0:
            available = pd_time.strftime('%Y%m%d-%H:%M:%S').tolist()
            raise ValueError(
                f"Time {plot_time} not found. Available: {available}"
            )
        t = int(matches[0])

        # --- depth ----------------------------------------------------------
        if is_eta:
            z = None
            actual_depth = None
        else:
            if 'depth' not in ds_u.variables:
                raise KeyError("'depth' variable not found in file.")
            depth = np.asarray(ds_u.variables['depth'][:])
            z = int(np.argmin(np.abs(np.abs(depth) - abs(plot_depth))))
            actual_depth = float(depth[z])

        # --- 2-D slice ------------------------------------------------------
        if is_eta:
            eta_var = ds_u.variables['Eta']
            if 'depth' in eta_var.dimensions:
                # (time, depth=1, lat, lon) → take depth index 0
                data2d = _to_nan_array(eta_var[t, 0, :, :])
            else:
                # (time, lat, lon)
                data2d = _to_nan_array(eta_var[t, :, :])
            u_slice = v_slice = None
        elif is_hvel:
            u_slice = _to_nan_array(ds_u.variables['U'][t, z, :, :])
            v_slice = _to_nan_array(ds_v.variables['V'][t, z, :, :])
            data2d = np.sqrt(u_slice ** 2 + v_slice ** 2)
        else:
            data2d = _to_nan_array(ds_u.variables[var][t, z, :, :])
            u_slice = v_slice = None

        if data2d.shape != (len(lat), len(lon)):
            raise ValueError(
                f"Unexpected data shape {data2d.shape} vs "
                f"lat×lon=({len(lat)},{len(lon)})."
            )

        # --- bbox & clim ----------------------------------------------------
        extent = _validate_bbox(bbox, lon, lat)

        if clim is None:
            vmin = float(np.nanmin(data2d))
            vmax = float(np.nanmax(data2d))
            if np.isclose(vmin, vmax):
                vmin, vmax = vmin - 0.5, vmax + 0.5
            clim = (vmin, vmax)
        else:
            if len(clim) != 2 or clim[0] >= clim[1]:
                raise ValueError(f"Invalid clim: {clim}")

        # --- plot -----------------------------------------------------------
        fig = plt.figure(figsize=(9, 7))
        ax = fig.add_subplot(1, 1, 1, projection=ccrs.Mercator())
        data_crs = ccrs.PlateCarree()
        ax.set_extent(extent, crs=data_crs)

        if is_hvel:
            n = arrows_subsample

            # --- arrow-length control --------------------------------------
            if arrows_scale is None:
                # matplotlib autoscales; scale_units is irrelevant
                scale_kwargs = {'scale': None}
                if arrows_units is not None:
                    warnings.warn(
                        "arrows_units is ignored when arrows_scale is None "
                        "(matplotlib autoscaling is in effect).",
                        UserWarning,
                    )
            else:
                scale_kwargs = {
                    'scale': arrows_scale,
                    'scale_units': (arrows_units if arrows_units is not None
                                    else 'width'),
                }

            mappable = ax.quiver(
                lon[::n], lat[::n],
                u_slice[::n, ::n], v_slice[::n, ::n],
                data2d[::n, ::n],
                transform=data_crs, cmap=cmap_var,
                linewidth=0.25, headlength=5,
                **scale_kwargs,
            )
            mappable.set_clim(clim[0], clim[1])
        else:
            mappable = ax.pcolormesh(
                lon, lat, data2d,
                transform=data_crs, cmap=cmap_var,
                vmin=clim[0], vmax=clim[1], shading='auto',
            )

        ax.coastlines(linewidth=0.5)
        ax.add_feature(cfeature.RIVERS, linewidth=0.5)

        gl = ax.gridlines(
            draw_labels=True, linewidth=0.5, alpha=0.5,
            color='gray', linestyle='--',
        )
        gl.top_labels = False
        gl.right_labels = False
        gl.xlocator = mticker.MaxNLocator(nbins=8, steps=[1, 2, 2.5, 5, 10])
        gl.ylocator = mticker.MaxNLocator(nbins=6, steps=[1, 2, 2.5, 5, 10])
        gl.xformatter = LONGITUDE_FORMATTER
        gl.yformatter = LATITUDE_FORMATTER

        dt_str = plot_dt.strftime('%Y-%m-%d %H:%M:%S')
        if is_eta:
            ax.set_title(f"{modelname} {var_display}\n{dt_str}")
        else:
            ax.set_title(
                f"{modelname} {var_display} at "
                f"{abs(actual_depth):.1f} m depth\n{dt_str}"
            )

        fig.colorbar(
            mappable, ax=ax, label=var_units,
            orientation='horizontal', fraction=0.06, pad=0.07,
        )

        # --- output filename ------------------------------------------------
        time_tag = plot_dt.strftime('%Y%m%d-%H%M%S')
        depth_tag = 'surface' if is_eta else f"z{abs(actual_depth):.1f}m"
        model_tag = _slugify(modelname)
        filename_out = (f"{model_tag}_{var}_{time_tag}_{depth_tag}"
                        f".{output_format}")
        output_path = os.path.join(output_dir, filename_out)

        fig.savefig(output_path, dpi=dpi, bbox_inches='tight')
        if show:
            plt.show()
        else:
            plt.close(fig)

        print(f"[ok] Saved: {output_path}")
        return output_path

    finally:
        ds_u.close()
        if ds_v is not None:
            ds_v.close()
