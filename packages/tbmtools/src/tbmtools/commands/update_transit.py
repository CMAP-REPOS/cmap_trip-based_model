"""Prepare and run the ``update-transit`` command.

This command runs the transit network update pipeline. It prepares the
configured GTFS feeds, creates and loads a transit-network scenario in
Emme, verifies the resulting network, and exports transit data tables.

Examples
--------
Run the transit update::

    tbmtools update-transit

Aggregate identical trips before exporting::

    tbmtools update-transit --trip-aggregation
"""

import argparse
import logging
import time

from tbmtools import utils
from tbmtools.core import gtfs_scenario, transit_feed, transit_tables
from tbmtools.core.config import config
from tbmtools.project import project


def run(args: argparse.Namespace) -> None:
    """Run the complete transit network update pipeline.

    The pipeline prepares the transit-processing environment, extracts
    the rail network, cleans the configured GTFS feeds, creates and
    configures a GTFS scenario, loads the feeds, verifies the network,
    and exports transit tables.

    Parameters
    ----------
    args
        Parsed command-line arguments. The ``trip_aggregation``
        attribute indicates whether identical trips should be
        aggregated.

    Notes
    -----
    Progress and pipeline completion messages are written to the
    console and to ``update_transit.log`` in the project's ``Scripts``
    directory.
    """
    logger = logging.getLogger("update-transit")
    logger.setLevel("DEBUG")
    console_handler = logging.StreamHandler()
    log_file = project.dir.joinpath("Scripts", f"update_transit.log")
    file_handler = logging.FileHandler(log_file, mode="w", encoding="utf-8")
    logger.addHandler(console_handler)
    logger.addHandler(file_handler)
    console_handler.setLevel("WARNING")
    formatter = logging.Formatter("{asctime} - {levelname} - {message}",
                                  style="{",
                                  datefmt="%Y-%m-%d %H:%M")
    console_handler.setFormatter(formatter)
    file_handler.setFormatter(formatter)

    # Check for environment with arcpy.
    arcpy_env_name = "arcgispro-py3-tbmtools"
    utils.verify_env(arcpy_env_name)

    print("Running update-transit...")
    start = time.perf_counter()

    # Extract links and nodes from MRN.
    python_command = ["python", "-m", "tbmtools.core.extract_rail_network"]
    python_args = ["--mrn", str(config.mrn),
                   "--year", config.year,
                   "--missing-rail-links", config.missing_rail_links,
                   "--out-file", project.dir.joinpath('output', f'mrn_{config.year}.txt')]
    utils.conda_env(arcpy_env_name, python_command, python_args)

    # Clean transit feed files.
    feed_zips=[
        config.cta_feed,
        config.metra_feed,
        config.pace_feed,
        config.nictd_feed
    ]
    cleaned_feeds = transit_feed.clean_feeds(feed_zips)

    # Create a new scenario to represent the GTFS transit network.
    project.init_modeller()
    project.init_tools()
    update_scenario = project.create_scenario('900',
                                              scenario_title='GTFS Transit Network',
                                              overwrite=True)

    # Build a base network for mapping GTFS transit lines.
    gtfs_scenario.build_base_network(
        rail_network_file=project.dir.joinpath('output', f'mrn_{config.year}.txt'),
        scenario=update_scenario
        )

    # Configure the scenario to store GTFS data.
    gtfs_scenario.configure_schema(scenario=update_scenario)

    # Scale the database to support the amount of GTFS data.
    gtfs_scenario.modify_database(emmebank=project.modeller.emmebank)

    # Load GTFS data.
    transit_feed.load_feeds(cleaned_feeds, config.date, update_scenario, args.trip_aggregation)

    # Verify accuracy of the transit network.
    network_shp_dir = gtfs_scenario.export_network(update_scenario)
    feeds = ','.join(str(feed) for feed in cleaned_feeds)
    note_file = project.dir.joinpath('route_verification_notes.yml')
    logger.info(f'Verifying {update_scenario.title} scenario network')
    python_command = ["python", "-m", "tbmtools.core.verify_transit_network"]
    python_args = ["--network-shp-dir", network_shp_dir,
                   "--feeds", feeds,
                   "--notes", note_file,
                   "--out-dir", project.dir.joinpath('output'),
                   "--aprx-location", project.dir]
    if args.trip_aggregation:
        python_args.append("--trip-aggregation")
    utils.conda_env(arcpy_env_name, python_command, python_args)

    # Write data tables.
    transit_networks = ["rail"]
    if config.cta_feed in feed_zips or config.pace_feed in feed_zips:
        transit_networks.append("bus")
    if project.modeller.emmebank.scenario('901'):
        project.modeller.emmebank.delete_scenario('901')
    transformed_gtfs_scenario = project.copy_scenario(
        from_scenario='900',
        scenario_id='901',
        scenario_title='Transformed GTFS Transit Network'
    )
    transit_tables.transform_network(transformed_gtfs_scenario, args.trip_aggregation)
    transit_tables.export_itineraries(transit_networks,
                                      args.trip_aggregation,
                                      transformed_gtfs_scenario)

    # Export data tables for MHN and MRN.
    if not args.trip_aggregation:
        for transit_network in transit_networks:
            transit_tables.export_data_tables(transformed_gtfs_scenario, transit_network)

    end = time.perf_counter()
    elapsed = end - start
    logger.info(f'Finished transit update - {elapsed / 60:.6f} minutes')

    print(f"\nupdate-transit complete.\n{log_file}")


def register(subparsers: argparse._SubParsersAction) -> None:
    """Register the ``update-transit`` subcommand and its arguments.

    Parameters
    ----------
    subparsers
        Argument-parser subparsers collection to which the command will
        be added.

    Notes
    -----
    The parser sets ``run`` as the command callback and adds the
    ``--trip-aggregation`` option.
    """
    parser = subparsers.add_parser('update-transit',
                                   description=__doc__,
                                   formatter_class=argparse.RawDescriptionHelpFormatter,
                                   help=run.__doc__.splitlines()[0])
    parser.add_argument('--trip-aggregation',
                        action='store_true',
                        help='option to aggregate identical trips to a single transit line')
    parser.set_defaults(func=run)
