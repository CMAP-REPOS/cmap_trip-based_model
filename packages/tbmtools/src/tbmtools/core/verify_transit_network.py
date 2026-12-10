"""Prepare and run transit-network verification against GTFS feeds.

The script loads Emme network and feed shapefiles into an ArcGIS
project, creates a verification map, runs route-level network
comparisons, and writes a CSV report.
"""

import argparse
import csv
from collections import defaultdict
from importlib import resources
from pathlib import Path
from typing import Any, Iterable, Mapping, Sequence

import arcpy  # type: ignore
import yaml

from tbmtools.core import transit_feed, verification


def list_of_str(arg: str) -> list[str]:
    """Split a comma-separated command-line value into strings.

    Parameters
    ----------
    arg
        Comma-separated value.

    Returns
    -------
    Values produced by splitting ``arg`` on commas. Whitespace is not
    stripped.
    """
    return arg.split(',')


def create_verification_project(name: str, aprx_location: Path) -> Any:
    """Create or open an ArcGIS project for transit verification.

    Sets the project's default toolbox to the verification toolbox
    bundled with this module and saves the project.

    Parameters
    ----------
    name
        Project name and directory name under ``config.PROJ_DIR``.
    aprx_location
        Directory in which to create or open the ArcGIS project.

    Returns
    -------
    The created or opened ArcGIS project.
    """
    aprx_path = aprx_location.joinpath(name, f'{name}.aprx')
    pyt_path = resources.files("tbmtools.data").joinpath("VerifyTransitNetwork.pyt")
    if not aprx_path.exists():
        aprx = arcpy.mp.CreateArcGISProject(aprx_location, name)
    else:
        aprx = arcpy.mp.ArcGISProject(aprx_path)
    aprx.defaultToolbox = pyt_path
    aprx.save()

    return aprx


def feed_shps_to_gdb(feed_dir: str | Path, gdb: str | Path, prj: str | Path) -> None:
    """Project and merge a feed's shapefiles in a geodatabase.

    Each shapefile found recursively under ``feed_dir`` is projected to
    ``prj`` and written into ``gdb``. Projected feature classes sharing
    the same shapefile stem are then merged into one feature class.

    Parameters
    ----------
    feed_dir
        Root directory containing feed shapefiles.
    gdb
        Output geodatabase or feature dataset.
    prj
        Spatial reference used to project the shapefiles.
    """
    agency_name = transit_feed.get_agency_name(feed_dir).replace(" ", "")

    shp_fcs = defaultdict(list)
    for shp in feed_dir.rglob('*.shp'):
        fc_name = f'{agency_name}_{shp.parent.name}_{shp.stem}'
        arcpy.management.Project(in_dataset=str(shp),
                                 out_dataset=f'{gdb}/{fc_name}',
                                 out_coor_system=str(prj))
        shp_fcs[shp.stem] += [fc_name]

    for shp, fcs in shp_fcs.items():
        arcpy.management.Merge(inputs=fcs, output=f'{gdb}/{agency_name}_{shp}')


def load_verification_database(aprx: Any, network_shp_dir: str | Path,
        feeds: Iterable[str | Path]) -> None:
    """Load network and GTFS feed shapefiles into project geodatabase.

    Recreates the ``Network`` and ``Feeds`` feature datasets, imports
    the Emme network shapefiles, creates a transit-line-to-segment
    relationship class, and projects and merges the feed shapefiles into
    ``Feeds``.

    Parameters
    ----------
    aprx
        ArcGIS project whose default geodatabase will receive the data.
    network_shp_dir
        Directory containing the Emme network shapefiles and a
        projection file.
    feeds
        Feed directories whose shapefiles will be loaded.
    """
    # Load network shapefiles into project geodatabase.
    arcpy.env.workspace = aprx.defaultGeodatabase
    network_prj = min(Path(network_shp_dir).glob('*.prj'))

    if arcpy.Exists('Network'):
        arcpy.management.Delete('Network')

    network_dataset = arcpy.management.CreateFeatureDataset(
        out_dataset_path=aprx.defaultGeodatabase,
        out_name='Network',
        spatial_reference=str(network_prj)
        )
    
    network_shps = ['emme_links.shp',
                    'emme_nodes.shp',
                    'emme_tlines.shp',
                    'emme_tsegs.shp']
    for shp in network_shps:
        arcpy.conversion.FeatureClassToGeodatabase(Input_Features=str(Path(network_shp_dir, shp)),
                                                   Output_Geodatabase=network_dataset)
    
    arcpy.management.CreateRelationshipClass(origin_table='emme_tlines',
                                             destination_table='emme_tsegs',
                                             out_relationship_class='transit_line_segments',
                                             relationship_type='COMPOSITE',
                                             forward_label='transit_segments',
                                             backward_label='transit_line',
                                             message_direction='FORWARD',
                                             cardinality='ONE_TO_MANY',
                                             attributed='NONE',
                                             origin_primary_key='ID',
                                             origin_foreign_key='LINE_ID')
    
    # Load feed shapefiles into project geodatabase.
    if arcpy.Exists('Feeds'):
        arcpy.management.Delete('Feeds')
    
    feeds_dataset = arcpy.management.CreateFeatureDataset(out_dataset_path=aprx.defaultGeodatabase,
                                                          out_name='Feeds',
                                                          spatial_reference=str(network_prj))
    
    for feed in feeds:
        feed_shps_to_gdb(Path(feed), feeds_dataset, network_prj)


def build_verification_map(aprx: Any) -> None:
    """Build a symbolized verification map in an ArcGIS project.

    Removes existing maps, creates a map named ``Network Vs. Feed``,
    adds a basemap, and adds feature classes from the project's
    geodatabase to grouped layers. Applies the corresponding layer-file
    symbology where available.

    Parameters
    ----------
    aprx
        Project containing the loaded verification datasets.
    """
    suffix_lyrx = [("nodes", "NetworkNodes.lyrx"),
                   ("links", "NetworkLinks.lyrx"),
                   ("tsegs", "NetworkTransitSegments.lyrx"),
                   ("tlines", "NetworkTransitLines.lyrx"),
                   ("routes", "FeedRoutes.lyrx")]
    arcpy.env.workspace = aprx.defaultGeodatabase
    
    # Add datasets to a map.
    for project_map in aprx.listMaps():
        aprx.deleteItem(project_map)

    verification_map = aprx.createMap('Network Vs. Feed')
    verification_map.addBasemap('Streets (Night)')

    for fd in arcpy.ListDatasets():
        group_layer = verification_map.createGroupLayer(fd)
        for fc in arcpy.ListFeatureClasses(feature_dataset=fd):
            fc_path = Path(aprx.defaultGeodatabase, fd, fc)
            layer = verification_map.addDataFromPath(str(fc_path))
            for suffix, lyrx in suffix_lyrx:
                if fc.endswith(suffix):
                    lyrx_path = resources.files("tbmtools.data").joinpath(lyrx)
                    arcpy.management.ApplySymbologyFromLayer(layer, lyrx_path)
            verification_map.addLayerToGroup(group_layer, layer)
            verification_map.removeLayer(layer)
    aprx.save()


def list_verification_jobs(feeds: Iterable[str | Path], verification_gdb: str | Path,
        trip_aggregation: bool) -> list[tuple[str, str, str, str, str, str | Path]]:
    """Build route-level verification job descriptions for the feeds.

    Seasonal routes are excluded. Each job specifies the agency, route,
    network transit-line and transit-segment feature classes, agency
    route feature class, and verification geodatabase.

    Parameters
    ----------
    feeds
        Feed directories to include.
    verification_gdb
        Geodatabase containing the network and feed verification data.
    trip_aggregation
        Whether identical trips have been aggregated into route names.

    Returns
    -------
    Jobs represented as::
        (agency_name, route_id, transit_lines, transit_segments,
        feed_routes, verification_gdb)
    tuples.
    """
    jobs = []
    for feed in feeds:
        agency_name = transit_feed.get_agency_name(feed)
        if trip_aggregation:

            # `inro.emme.data.network.transit.import_from_gtfs` uses
            # route_name=route_short_name.
            route_names = [transit_feed.get_route_short_name(feed, id)
                           for id in transit_feed.get_route_ids(feed)
                           if id not in transit_feed.get_seasonal_routes(feed)]
        else:
            
            # `inro.emme.data.network.transit.import_schedule_from_gtfs`
            # uses route_name=route_id.
            route_names = [id
                           for id in transit_feed.get_route_ids(feed)
                           if id not in transit_feed.get_seasonal_routes(feed)]
        for route_name in route_names:
            jobs.append((agency_name,
                         route_name,
                         'emme_tlines',
                         'emme_tsegs',
                         f'{agency_name.replace(" ", "")}_routes',
                         verification_gdb))

    return jobs


def write_verification_report(results: Iterable[Mapping[str, Any]],
        notes: dict[str, dict[str, str]], out_dir: str | Path) -> None:
    """Write route verification results to a CSV report.

    Writes ``transit_line_verification_report.csv`` in ``out_dir``.
    Results with a defined segment match percentage are written with
    their distance, match percentage, outlier service miles, and any
    route note. Results without transit segments are reported to
    standard output only.

    Parameters
    ----------
    results
        Verification results containing ``agency_name``, ``route_id``,
        ``dist``, ``tseg_match_pct``, and ``outlier_srvcmi`` fields.
    notes
        Notes indexed by agency name and then route ID.
    out_dir
        Directory in which to write the report.
    """
    out_file = Path(out_dir, 'transit_line_verification_report.csv')
    with open(out_file, 'w', newline='') as f:
        writer = csv.writer(f)
        header = ['agency_name',
                  'route_id',
                  'dist',
                  'match_pct',
                  'outlier_srvcmi',
                  'note']
        writer.writerow(header)
        for result in results:
            if result['tseg_match_pct'] is not None:
                if result['route_id'] in notes[result['agency_name']]:
                    note = notes[result['agency_name']][result['route_id']]
                else:
                    note = ''
                row = [result['agency_name'],
                       result['route_id'],
                       result['dist'],
                       round(result['tseg_match_pct'], 1),
                       round(result['outlier_srvcmi'], 1),
                       note]
                writer.writerow(row)


def parse_args(argv: Sequence[str] | None = None) -> argparse.Namespace:
    """Parse command-line arguments for the verification workflow.

    Parameters
    ----------
    argv
        Arguments to parse. If omitted, arguments are read from
        ``sys.argv``.

    Returns
    -------
    Parsed verification workflow arguments.
    """
    parser = argparse.ArgumentParser(description='verify network imported from GTFS')
    parser.add_argument('--network-shp-dir',
                        help='path to directory containing network shapefiles')
    parser.add_argument('--feeds',
                        type=list_of_str,
                        help='comma-separated paths to feed directories')
    parser.add_argument('--notes',
                        type=Path,
                        help='path to YML file containing route verification notes')
    parser.add_argument('--out-dir',
                        type=Path,
                        help='path to output directory')
    parser.add_argument('--aprx-location',
                        type=Path,
                        help='path to location where ArcGIS Pro project will be created')
    parser.add_argument('--trip-aggregation',
                        action='store_true',
                        help='option to aggregate identical trips to a single transit line')

    return parser.parse_args(argv)


def main() -> None:
    """Run the verification workflow from command-line args.

    Parses network-shapefile, feed-directory, notes-file, and
    output-directory arguments; prepares the ArcGIS project and
    datasets; runs verification; and writes the CSV report.
    """
    args = parse_args()
    
    # Prepare verification analysis.
    aprx = create_verification_project("VerifyTransitNetwork", args.aprx_location)
    load_verification_database(aprx, args.network_shp_dir, args.feeds)
    build_verification_map(aprx)

    # Perform verification analysis.
    jobs = list_verification_jobs(args.feeds,
                                  aprx.defaultGeodatabase,
                                  args.trip_aggregation)
    results = verification.verify_transit_lines(jobs)
    with open(args.notes, 'r') as f:
        verification_notes = yaml.safe_load(f)
    write_verification_report(results, verification_notes, args.out_dir)


if __name__ == '__main__':
    main()
