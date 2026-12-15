#!/usr/bin/env python
"""
Galaxy wrapper for plot_MarineModeling_snapshot.

Resolves link files, maps Galaxy arguments to the function signature,
and writes a single PNG named 'output.png' in the working directory.
"""
import argparse
import os
import shutil
import sys
import urllib.request

from LatLon_map_function import plot_MarineModeling_snapshot


def _read_link(link_file):
    """Return the first non-empty line of a text file."""
    with open(link_file) as fh:
        for line in fh:
            line = line.strip()
            if line:
                return line
    raise ValueError(f"No URL/path found in {link_file}")


def _resolve_input(link_file, workdir):
    """
    If the link is a URL, download it; if it is a local path, copy it.
    Returns the local path of the NetCDF file.
    """
    target = _read_link(link_file)
    basename = os.path.basename(target.split("?")[0]) or "input.nc"
    local = os.path.join(workdir, basename)

    if target.lower().startswith(("http://", "https://", "ftp://")):
        try:
            urllib.request.urlretrieve(target, local)
        except Exception as exc:
            raise RuntimeError(f"Failed to download {target}: {exc}") from exc
    else:
        if not os.path.isfile(target):
            raise FileNotFoundError(
                f"Path from link file does not exist: {target}")
        shutil.copy(target, local)
    return local


def main():
    p = argparse.ArgumentParser(
        description="Galaxy wrapper for plot_MarineModeling_snapshot")
    p.add_argument("--var", required=True)

    # Single-variable inputs
    p.add_argument("--netcdf_file")
    p.add_argument("--link_file")
    # horiz_vel inputs
    p.add_argument("--u_file")
    p.add_argument("--v_file")
    p.add_argument("--u_link_file")
    p.add_argument("--v_link_file")

    p.add_argument("--plot_time", required=True)
    p.add_argument("--plot_depth", type=float, default=0.0)
    p.add_argument("--modelname", required=True)

    p.add_argument("--clim_min", type=float)
    p.add_argument("--clim_max", type=float)

    p.add_argument("--bbox_lon_min", type=float)
    p.add_argument("--bbox_lon_max", type=float)
    p.add_argument("--bbox_lat_min", type=float)
    p.add_argument("--bbox_lat_max", type=float)

    p.add_argument("--dpi", type=int, default=300)
    p.add_argument("--arrows_subsample", type=int, default=5)
    p.add_argument("--arrows_scale", type=float)
    p.add_argument("--arrows_units", default=None)

    p.add_argument("--output", default="output.png")

    args = p.parse_args()
    workdir = os.getcwd()

    # --- Resolve file paths ------------------------------------------------
    if args.var == "horiz_vel":
        if args.u_file and args.v_file:
            u_path, v_path = args.u_file, args.v_file
        elif args.u_link_file and args.v_link_file:
            u_path = _resolve_input(args.u_link_file, workdir)
            v_path = _resolve_input(args.v_link_file, workdir)
        else:
            sys.exit("For 'horiz_vel' provide either U/V files or "
                     "U/V link files.")
        filepath = (u_path, v_path)
        filepath_v = None
    else:
        if args.netcdf_file:
            filepath = args.netcdf_file
        elif args.link_file:
            filepath = _resolve_input(args.link_file, workdir)
        else:
            sys.exit(f"No input file provided for variable {args.var}.")
        filepath_v = None

    # --- Colour limits / bbox ----------------------------------------------
    clim = None
    if args.clim_min is not None and args.clim_max is not None:
        clim = (args.clim_min, args.clim_max)

    bbox = None
    if all(x is not None for x in (args.bbox_lon_min, args.bbox_lon_max,
                                   args.bbox_lat_min, args.bbox_lat_max)):
        bbox = (args.bbox_lon_min, args.bbox_lon_max,
                args.bbox_lat_min, args.bbox_lat_max)

    # --- Call the function -------------------------------------------------
    # Convert positive input to negative (keep 0 as-is)
    plot_depth = -args.plot_depth if args.plot_depth > 0 else 0.0

    out = plot_MarineModeling_snapshot(
        filepath=filepath,
        var=args.var,
        plot_time=args.plot_time,
        plot_depth=plot_depth,
        modelname=args.modelname,
        filepath_v=filepath_v,
        clim=clim,
        bbox=bbox,
        output_dir=".",
        output_format="png",          # Galaxy previews PNG
        dpi=args.dpi,
        arrows_subsample=args.arrows_subsample,
        arrows_scale=args.arrows_scale,
        arrows_units=args.arrows_units if args.arrows_units else None,
        show=False,
    )

    # Normalise the output name for Galaxy
    if os.path.abspath(out) != os.path.abspath(args.output):
        os.replace(out, args.output)


if __name__ == "__main__":
    main()
