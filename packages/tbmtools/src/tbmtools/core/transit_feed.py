"""Read, clean, classify, and import transit agency GTFS feeds.

The module extracts feed information, applies agency-specific
corrections, classifies routes by service type, and imports cleaned
feeds into an Emme scenario through the configured Modeller connection.
"""

import logging
import shutil
from pathlib import Path
from typing import Any, Iterable
from zipfile import ZipFile

import pandas as pd

from tbmtools.core.config import config
from tbmtools.project import project

agency_modes = {'CHICAGO TRANSIT AUTHORITY': [
                                              'rail',
                                              'express_bus',
                                              'regular_bus'
                                             ],
                'METRA': ['rail'],
                'PACE': [
                         'local_bus',
                         'express_bus',
                         'regular_bus'
                        ],
                'NORTHERN INDIANA COMMUTER TRANSPORTATION DISTRICT': ['rail']}

logger = logging.getLogger("update-transit")


def get_agency_id(feed_dir: str | Path) -> str:
    """Return the agency ID declared by a GTFS feed.

    Parameters
    ----------
    feed_dir
        Directory containing the feed's ``agency.txt`` file.

    Returns
    -------
    Value of the first row's ``agency_id`` field.
    """
    df = pd.read_csv(Path(feed_dir).joinpath('agency.txt'), skipinitialspace=True)

    return df.at[0, 'agency_id']


def get_agency_name(feed_dir: str | Path) -> str:
    """Return the agency name declared by a GTFS feed.

    Parameters
    ----------
    feed_dir
        Directory containing the feed's ``agency.txt`` file.

    Returns
    -------
    Value of the first row's ``agency_name`` field.
    """
    df = pd.read_csv(Path(feed_dir).joinpath('agency.txt'), skipinitialspace=True)

    return df.at[0, 'agency_name']


def get_route_ids(feed_dir: str | Path) -> list[str]:
    """Return all route IDs in a GTFS feed.

    Parameters
    ----------
    feed_dir
        Directory containing the feed's ``routes.txt`` file.

    Returns
    -------
    Route IDs from the ``route_id`` column.
    """
    df = pd.read_csv(Path(feed_dir).joinpath('routes.txt'),
                     dtype={'route_id': 'str'})
    route_ids = df['route_id'].tolist()

    return route_ids


def get_route_short_name(feed_dir: str | Path, route_id: str) -> str:
    """Look up a route's short name by its route ID.

    Parameters
    ----------
    feed_dir
        Directory containing the feed's ``routes.txt`` file.
    route_id
        ID of the route to look up.

    Returns
    -------
    Short name for the matching route.
    """
    df = pd.read_csv(Path(feed_dir).joinpath('routes.txt'),
                     dtype=str,
                     skipinitialspace=True)
    s = df.loc[df['route_id'] == route_id, 'route_short_name']

    if len(s) > 1:
        raise ValueError(f"More than one route found with route_id='{route_id}' in {feed_dir}.")

    return s.iat[0]


def cta_cleaner(file: Path, df: pd.DataFrame, feed_dir: str | Path) -> pd.DataFrame:
    """Apply Chicago Transit Authority-specific GTFS corrections.

    Adds a missing ``agency_id`` column to ``agency.txt`` or
    ``routes.txt``, and fills missing route short names with their route
    IDs in ``routes.txt``.

    Parameters
    ----------
    file
        GTFS text file being processed.
    df
        Contents of ``file``.
    feed_dir
        Feed directory, used to read the agency ID when required.

    Returns
    -------
    The corrected feed table.
    """
    if file.name in ['agency.txt', 'routes.txt'] and 'agency_id' not in df.columns:

        # Add agency_id.
        if file.name == 'agency.txt':
            df['agency_id'] = 'CTA'
        elif file.name == 'routes.txt':
            df['agency_id'] = get_agency_id(feed_dir)
        logger.info(f"{file.name} - added agency_id column")

        # Move agency_id to first column.
        cols = df.columns.tolist()
        df = df[cols[-1:] + cols[:-1]]
    if file.name == 'routes.txt':

        # Fill missing route_short_name values with route_id values.
        missing_route_short_name = df['route_short_name'].isna()
        if len(df[missing_route_short_name]) > 0:
            df.loc[missing_route_short_name, 'route_short_name'] = df['route_id']
            logger.info(f"{file.name} - filled missing route_short_name values")

    return df


def pace_cleaner(file: Path, df: pd.DataFrame, feed_dir: str | Path) -> pd.DataFrame:
    """Apply Pace-specific GTFS corrections.

    For ``routes.txt``, adds a missing agency ID and fills missing route
    short names using the route ID prefix before the first hyphen. For
    ``shapes.txt``, adds an empty ``shape_dist_traveled`` column if
    absent.

    Parameters
    ----------
    file
        GTFS text file being processed.
    df
        Contents of ``file``.
    feed_dir
        Feed directory, used to read the agency ID when required.

    Returns
    -------
    The corrected feed table.
    """
    if file.name == 'routes.txt':
        if 'agency_id' not in df.columns:

            # Add agency_id.
            df['agency_id'] = get_agency_id(feed_dir)
            logger.info(f"{file.name} - added agency_id column")

            # Move agency_id to first column.
            cols = df.columns.tolist()
            df = df[cols[-1:] + cols[:-1]]
        missing_route_short_name = df['route_short_name'].isna()
        if len(df[missing_route_short_name]) > 0:

            # Fill missing route_short_name values with route_id values.
            df.loc[missing_route_short_name, 'route_short_name'] = (
                df['route_id'].astype('string').apply(lambda x: x.split('-')[0])
            )
            logger.info(f"{file.name} - filled missing route_short_name values")
    elif file.name == 'shapes.txt':
        if 'shape_dist_traveled' not in df.columns:

            # Add shape_dist_traveled.
            df['shape_dist_traveled'] = ''
            logger.info(f"{file.name} - added shape_dist_traveled column")

    return df


def nictd_cleaner(file: Path, df: pd.DataFrame, feed_dir: str | Path) -> pd.DataFrame:
    """Remove Northern Indiana trips that have no stop-time records.

    Parameters
    ----------
    file
        GTFS text file being processed.
    df
        Contents of ``file``.
    feed_dir
        Feed directory containing ``stop_times.txt``.

    Returns
    -------
    The input table with trips absent from ``stop_times.txt`` removed
    when processing ``trips.txt``; other tables are returned unchanged.
    """
    if file.name == 'trips.txt':
        feed_dir = Path(feed_dir)
        stop_times_df = pd.read_csv(feed_dir.joinpath('stop_times.txt'))
        missing_stop_times_df = df[~df['trip_id'].isin(stop_times_df['trip_id'])]
        if len(missing_stop_times_df) > 0:
            df = df[~df['trip_id'].isin(missing_stop_times_df['trip_id'])]
            logger.info(f"{file.name} - dropped trips without stop times: "
                        f"{missing_stop_times_df['trip_id'].tolist()}")

    return df


def clean(feed_dir: str | Path, out_dir: str | Path) -> Path:
    """Clean GTFS files and write the agency-specific feed to disk.

    Reads text files from the input directory, skips files whose names
    contain ``'license'``, and applies the cleaner for the detected
    agency where one is defined. Cleaned files are written under a
    subdirectory named for the agency.

    Parameters
    ----------
    feed_dir
        Directory containing the source GTFS files, including
        ``agency.txt``.
    out_dir
        Parent directory for the cleaned feed output.

    Returns
    -------
    Path to the agency-named directory containing the cleaned files.
    """
    Path(out_dir).mkdir(exist_ok=True)
    agency_name = get_agency_name(feed_dir)
    feed_files = Path(feed_dir).glob('*.txt')
    for file in feed_files:
        if 'license' not in file.name:

            # Read file.
            df = pd.read_csv(file,
                             dtype={'route_short_name': 'str'},
                             skipinitialspace=True,
                             low_memory=False)

            # Clean file as needed based on agency.
            if agency_name.upper() == 'CHICAGO TRANSIT AUTHORITY':
                df = cta_cleaner(file, df, feed_dir)
            elif agency_name.upper() == 'PACE':
                df = pace_cleaner(file, df, feed_dir)
            elif agency_name.upper() == 'NORTHERN INDIANA COMMUTER TRANSPORTATION DISTRICT':
                df = nictd_cleaner(file, df, feed_dir)
            clean_feed_dir = Path(out_dir, agency_name)
            clean_feed_dir.mkdir(exist_ok=True)
            df.to_csv(clean_feed_dir.joinpath(file.name), index=False)

    return clean_feed_dir


def clean_feeds(feed_zips: Iterable[Path]) -> list[Path]:
    """Extract and clean GTFS feed archives.

    Each archive is extracted under the configured raw-feed directory.
    If the extracted files are nested in a subdirectory, they are moved
    up one level before the feed is cleaned.

    Parameters
    ----------
    feed_zips
        Paths to GTFS ZIP archives.

    Returns
    -------
    Paths to the cleaned feed directories, in input order.
    """
    cleaned_feeds = []
    for feed_zip in feed_zips:
        raw_feed_dir = project.db_dir.joinpath('raw_transit_feeds', feed_zip.stem)
        with ZipFile(feed_zip, 'r') as zip:
            zip.extractall(path=raw_feed_dir)

        # Handle nested directories.
        for item in raw_feed_dir.iterdir():
            if item.is_dir():
                for file in item.iterdir():
                    file.replace(raw_feed_dir.joinpath(file.name))
                item.rmdir()
        logger.info(f"Cleaning {raw_feed_dir}")
        cleaned_feed = clean(feed_dir=raw_feed_dir,
                             out_dir=project.db_dir.joinpath('cleaned_transit_feeds'))
        cleaned_feeds.append(cleaned_feed)

    return cleaned_feeds


def get_seasonal_routes(feed_dir: str | Path) -> list[str]:
    """Return configured seasonal CTA or Pace route IDs.

    Seasonal route short names are matched against agency-specific
    configuration values.

    Parameters
    ----------
    feed_dir
        Directory containing the feed's ``agency.txt`` and
        ``routes.txt`` files.

    Returns
    -------
    IDs of routes whose short names are configured as seasonal.
    Returns an empty list for agencies other than CTA and Pace or when
    there are no matches.
    """
    agency_name = get_agency_name(feed_dir).upper()
    df = pd.read_csv(Path(feed_dir).joinpath('routes.txt'), skipinitialspace=True)
    if agency_name == 'CHICAGO TRANSIT AUTHORITY':
        seasonal_routes = df.loc[(df['route_short_name'].isin(config.seasonal_cta))]
    elif agency_name == 'PACE':
        seasonal_routes = df.loc[(df['route_short_name'].isin(config.seasonal_pace))]
    else:
        seasonal_routes = pd.DataFrame()

    if not seasonal_routes.empty:
        return seasonal_routes['route_id'].astype('string').tolist()
    else:
        return []


def get_local_routes(feed_dir: str | Path) -> list[str]:
    """Return Pace local, shuttle, circulator, and trolley route IDs.

    Seasonal routes are excluded from the result.

    Parameters
    ----------
    feed_dir
        Directory containing the Pace feed's ``agency.txt`` and
        ``routes.txt`` files.

    Returns
    -------
    IDs of matching non-seasonal Pace routes.
    """
    agency_name = get_agency_name(feed_dir).upper()
    df = pd.read_csv(Path(feed_dir).joinpath('routes.txt'), skipinitialspace=True)
    seasonal_routes = get_seasonal_routes(feed_dir)
    if agency_name == 'PACE':
        local_routes = df.loc[
            df['route_long_name'].str.contains('local|shuttle|circulator|trolley',
                                               case=False)
        ]

    return [i
            for i in local_routes['route_id'].astype('string').tolist()
            if i not in seasonal_routes]


def get_express_routes(feed_dir: str | Path) -> list[str]:
    """Return configured or name-matched CTA and Pace express route IDs.

    Seasonal routes are excluded. CTA routes are matched by express-like
    long names or configured short names; Pace routes are matched by
    express, Pulse, or limited long names or configured short names.

    Parameters
    ----------
    feed_dir
        Directory containing the feed's ``agency.txt`` and
        ``routes.txt`` files.

    Returns
    -------
    IDs of matching non-seasonal routes.
    """
    agency_name = get_agency_name(feed_dir).upper()
    df = pd.read_csv(Path(feed_dir).joinpath('routes.txt'), skipinitialspace=True)
    seasonal_routes = get_seasonal_routes(feed_dir)
    if agency_name == 'CHICAGO TRANSIT AUTHORITY':
        express_routes = df.loc[(df['route_long_name'].str.contains('express|exp.',
                                                                    case=False))
                                | (df['route_short_name'].isin(config.express_cta))]
    elif agency_name == 'PACE':
        express_routes = df.loc[
            (df['route_long_name'].str.contains('express|pulse|limited',
                                                case=False))
            | (df['route_short_name'].isin(config.express_pace))
        ]

    return [i
            for i in express_routes['route_id'].astype('string').tolist()
            if i not in seasonal_routes]


def get_regular_routes(feed_dir: str | Path) -> list[str]:
    """Return route IDs not classified as seasonal, express, or local.

    For Pace, local routes are also excluded. For other agencies, only
    seasonal and express classifications are excluded.

    Parameters
    ----------
    feed_dir
        Directory containing the feed's ``agency.txt`` and
        ``routes.txt`` files.

    Returns
    -------
    IDs of routes not included in the applicable special-route groups.
    """
    agency_name = get_agency_name(feed_dir).upper()
    df = pd.read_csv(Path(feed_dir).joinpath('routes.txt'), skipinitialspace=True)
    s = df['route_id'].astype('string')
    seasonal_routes = get_seasonal_routes(feed_dir)
    express_routes = get_express_routes(feed_dir)
    if agency_name == 'PACE':
        local_routes = get_local_routes(feed_dir)
        regular_routes = [i
                          for i in s.tolist()
                          if i not in seasonal_routes + local_routes + express_routes]
    else:
        regular_routes = [i
                          for i in s.tolist()
                          if i not in seasonal_routes + express_routes]

    return regular_routes


def load(feed_dir: str | Path, date: str, scenario: Any, trip_aggregation: bool) -> None:
    """Import a GTFS feed into an Emme scenario.

    Selects route types, route IDs, and vehicle representations
    according to the feed agency and configured modes. Imports each
    available agency mode for the requested service date, using either
    trip aggregation or schedule import. The configured Modeller
    connection and schema must be available before calling this
    function.

    Parameters
    ----------
    feed_dir
        Directory containing the GTFS feed files.
    date
        Service date to import.
    scenario
        Scenario into which transit service is imported.
    trip_aggregation
        If ``True``, import trips using headway aggregation and split
        times; otherwise, import the schedule without trip aggregation.

    Raises
    ------
    KeyError
        If the agency name has no entry in :data:`agency_modes`.
    ValueError
        If an agency or mode is not handled by the import configuration.
    """
    feed_dir = Path(feed_dir)
    agency_id = get_agency_id(feed_dir)
    agency_name = get_agency_name(feed_dir).upper()
    modes = agency_modes[agency_name]
    available_info = {'route_name': 'TRANSIT_LINE#route_name',
                      'trip_id': 'TRANSIT_LINE#trip_id',
                      'stop_name': 'TRANSIT_SEGMENT#stop_name',
                      'agency_name': 'TRANSIT_LINE#agency_name',
                      'bikes_allowed': '@bikes_allowed',
                      'direction_id': '@direction',
                      'line_offset': '@first_departure',
                      'trip_headsign': 'TRANSIT_LINE#trip_headsign',
                      'wheelchair_accessible': '@wheelchair_access'}
    if agency_name == 'CHICAGO TRANSIT AUTHORITY':
        del available_info['bikes_allowed']
        del available_info['trip_headsign']
    elif agency_name == 'METRA':
        del available_info['wheelchair_accessible']
        del available_info['bikes_allowed']
    elif agency_name == 'PACE':
        del available_info['wheelchair_accessible']
        del available_info['trip_headsign']
    elif agency_name == 'NORTHERN INDIANA COMMUTER TRANSPORTATION DISTRICT':
        del available_info['wheelchair_accessible']
        del available_info['bikes_allowed']
    for mode in modes:
        mapmatching_criteria={

            # Recommended starting simplify tolerance 0.01 miles.
            # Calibrated using PACE 607.
            'simplify_tolerance': 0.15,

            # Decrease number of paths to improve runtime. Minimum of 5.
            'max_number_of_paths': 10,

            # Decrease number of points to improve runtime.
            # Minimum of 5.
            'max_number_of_points': 10,

            # Recommended starting primary radius 0.625 miles.
            # Minimum of 0.001 miles. Calibrated using PACE 381.
            'primary_radius': 0.157,

            # Recommended starting outlier radius 0.3125 miles.
            # Only used to generate warnings.
            'outlier_radius': 0.0625,

            # Distance factor > drift factor prefers shorter paths.
            # Minimum of 1.
            'distance_factor': 1,

            # Drift factor > distance factor prefers paths matching
            # shape. Minimum of 1. Calibrated using CTA 52.
            'drift_factor': 29,

            # Ends drift factor applies to first
            # and last points of paths.
            'ends_drift_factor': 30,
            'shortest_path_attribute': 'length'
        }
        if agency_name == 'CHICAGO TRANSIT AUTHORITY':
            if mode == 'rail':
                route_types=['1']
                route_ids='ALL'
                if trip_aggregation:
                    route_rep = {'1': {'ttf': 'ft1', 'vehicle': '3'}}
                else:
                    route_rep = {'1': '3'}
            elif mode == 'express_bus':
                route_types=['3']
                route_ids=get_express_routes(feed_dir)
                if trip_aggregation:
                    route_rep = {'3': {'ttf': 'ft1', 'vehicle': '32'}}
                else:
                    route_rep = {'3': '32'}
            elif mode == 'regular_bus':
                route_types=['3']
                route_ids=get_regular_routes(feed_dir)
                if trip_aggregation:
                    route_rep = {'3': {'ttf': 'ft1', 'vehicle': '26'}}
                else:
                    route_rep = {'3': '26'}
            else:
                raise ValueError(f'Unknown {agency_name} mode '
                                 '-- review transit_feed.agency_modes')
        elif agency_name == 'METRA':
            route_types = ['2']
            route_ids = 'ALL'
            if trip_aggregation:
                    route_rep = {'2': {'ttf': 'ft1', 'vehicle': '11'}}
            else:
                route_rep =  {'2': '11'}
        elif agency_name == 'PACE':
            if mode == 'local_bus':
                route_types = ['3']
                route_ids = get_local_routes(feed_dir)
                if trip_aggregation:
                    route_rep = {'3': {'ttf': 'ft1', 'vehicle': '30'}}
                else:
                    route_rep = {'3': '30'}
            elif mode == 'express_bus':
                route_types = ['3']
                route_ids = get_express_routes(feed_dir)
                if trip_aggregation:
                    route_rep = {'3': {'ttf': 'ft1', 'vehicle': '29'}}
                else:
                    route_rep = {'3': '29'}
            elif mode == 'regular_bus':
                route_types = ['3']
                route_ids = get_regular_routes(feed_dir)
                if trip_aggregation:
                    route_rep = {'3': {'ttf': 'ft1', 'vehicle': '28'}}
                else:
                    route_rep = {'3': '28'}
            else:
                raise ValueError(f'Unknown {agency_name} mode '
                                 '-- review transit_feed.agency_modes')
        elif agency_name == 'NORTHERN INDIANA COMMUTER TRANSPORTATION DISTRICT':
            route_types = ['2']
            route_ids = 'ALL'
            if trip_aggregation:
                    route_rep = {'2': {'ttf': 'ft1', 'vehicle': '11'}}
            else:
                route_rep = {'2': '21'}
        else:
            raise ValueError('Unknown agency ID -- review agency.txt')
        shp_dir = feed_dir.joinpath('modes', mode)
        if shp_dir.exists():
            shutil.rmtree(shp_dir)
        feed_dir.joinpath('modes', mode).mkdir(parents=True)
        selection={'route_types': route_types,
                   'date': date,
                   'start_time': '00:00',
                   'end_time': '23:59',
                   'agency_ids': [str(agency_id)],
                   'route_ids': route_ids}
        if trip_aggregation:
            project.import_from_gtfs(
                gtfs_dir=feed_dir,
                gtfs_information=available_info,
                selection=selection,

                # Route representation format:
                # {route type ID: {ttf: ttf ID, vehicle: vehicle ID}}.
                route_representation=route_rep,
                mapmatching_criteria=mapmatching_criteria,
                use_shapes=feed_dir.joinpath('shapes.txt').exists(),
                headway_calc_type='DEPARTURES_STUDY_PERIOD',
                stop_variance=0,
                split_times=True,
                shapefile_dir=shp_dir,
                scenario=scenario,
                period_headways=[{'hdw': '@hdw_nt1',
                                  'start_time': '00:00',
                                  'end_time': '06:00'},
                                 {'hdw': '@hdw_am',
                                  'start_time': '06:00',
                                  'end_time': '09:00'},
                                 {'hdw': '@hdw_md',
                                  'start_time': '09:00',
                                  'end_time': '16:00'},
                                 {'hdw': '@hdw_pm',
                                  'start_time': '16:00',
                                  'end_time': '18:00'},
                                 {'hdw': '@hdw_nt2',
                                  'start_time': '18:00',
                                  'end_time': '24:00'}]
            )
        else:
            project.import_schedule_from_gtfs(
                gtfs_dir=feed_dir,
                gtfs_information=available_info,
                selection=selection,

                # Route representation format:
                # {route type ID: vehicle ID}.
                route_representation=route_rep,
                function_id='1',
                overwrite=True,
                mapmatching_criteria=mapmatching_criteria,
                use_shapes=feed_dir.joinpath('shapes.txt').exists(),
                shapefile_dir=shp_dir,
                scenario=scenario
            )


def load_feeds(cleaned_feeds: Iterable[str | Path], date: str, scenario: Any,
        trip_aggregation: bool) -> None:
    """Load cleaned GTFS feeds into an Emme scenario.

    Parameters
    ----------
    cleaned_feeds
        Paths to cleaned GTFS feed directories.
    date
        Service date used when importing the feeds.
    scenario
        Scenario into which the transit service is loaded.
    trip_aggregation
        If ``True``, import identical trips as aggregated transit lines.
    """
    for feed in cleaned_feeds:
        logger.info(f"Loading {feed}")

        # # TODO add parameter for feeds to use different dates.
        # if transit_feed.get_agency_name(feed).upper() == 'METRA':
        #     date = '20221026'
        # else:
        #     date = args.date
        load(feed_dir=feed,
             date=date,
             scenario=scenario,
             trip_aggregation=trip_aggregation)
