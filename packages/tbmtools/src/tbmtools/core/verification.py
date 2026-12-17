"""Measure agreement between Emme transit networks and GTFS routes.

The module uses ArcPy to select network transit lines and segments,
match them to GTFS feed routes, and measure route precision across
distance thresholds. Measurements can be distributed across worker
processes.
"""

import multiprocessing
import os
from collections.abc import Sequence
from typing import Any

import arcpy  # type: ignore
from tqdm import tqdm


def sql_text(value: object) -> str:
    """Quote a value for use as a SQL string literal.

    Single quotes in the value are escaped by doubling them.

    Parameters
    ----------
    value
        Value to convert to a SQL string literal.

    Returns
    -------
    The stringified value enclosed in single quotes and SQL-escaped.
    """
    return "'" + str(value).replace("'", "''") + "'"


def select_network_lines(tlines: str, agency_name: str, route_id: str) -> str:
    """Create a feature layer for a network route.

    Selects transit lines matching the agency name and a route-name
    prefix based on ``route_id``.

    Parameters
    ----------
    tlines
        Transit-line feature class or layer.
    agency_name
        Agency name to match.
    route_id
        Route ID used to match the beginning of the network route name.

    Returns
    -------
    Name of the selected transit-line feature layer.

    Raises
    ------
    ValueError
        If no network transit line matches the agency and route.
    """
    lyr = f"{tlines}_{agency_name}_{route_id}"

    agency_name_field = arcpy.AddFieldDelimiters(tlines, "F_agency_na")
    route_name_field = arcpy.AddFieldDelimiters(tlines, "F_route_nam")
    
    sel_exp = (f"{agency_name_field} = {sql_text(agency_name)} "
               + f"AND {route_name_field} LIKE {sql_text(f'{route_id} -%')}")
    arcpy.management.MakeFeatureLayer(in_features=tlines,
                                      out_layer=lyr,
                                      where_clause=sel_exp)

    tline_sel_count = int(arcpy.management.GetCount(lyr)[0])
    if tline_sel_count <= 0:
        raise ValueError(f'{agency_name} route {route_id} not found in network. '
                         'Check EMME Logbook for errors during GTFS import.')

    return lyr


def select_network_segments(tsegs: str, tline_sel: str) -> str:
    """Create a feature layer for segments belonging to selected lines.

    Parameters
    ----------
    tsegs
        Transit-segment feature class or layer.
    tline_sel
        Selected transit-line layer whose IDs determine the segments.

    Returns
    -------
    Name of the transit-segment feature layer.
    """
    tline_layer_name = tline_sel.split('\\')[-1]
    lyr = f"{tsegs}_{tline_layer_name}"

    line_ids = []
    with arcpy.da.SearchCursor(in_table=tline_sel, field_names='ID') as cursor:
        for row in cursor:
            line_ids.append(sql_text(row[0]))

    sel_exp = f"LINE_ID IN ({', '.join(line_ids)})"
    arcpy.management.MakeFeatureLayer(in_features=tsegs,
                                      out_layer=lyr,
                                      where_clause=sel_exp)

    # Verify that stops are not assigned to junction nodes.
    with arcpy.da.SearchCursor(
        in_table=lyr,
        field_names=["LINE_ID",
                    "SEG_NUM",
                    "INODE",
                    "CAN_ALIGHT",
                    "CAN_BOARD",
                    "F_stop_name"],
        where_clause=("(INODE >= 39000 And INODE < 40000) "
                      "Or (INODE >= 49000 And INODE < 50000)")
    ) as cursor:
        for row in cursor:
            if row[3] == 1 or row[4] == 1:
                raise ValueError("Boarding or alighting allowed at junction node: "
                                 f"line={row[0]} segno={row[1]} "
                                 f"i={row[2]} stop_name={row[5]}")

    return lyr


def select_feed_route(routes: str, route_id: str) -> str:
    """Create a feature layer for a feed route ID.

    Parameters
    ----------
    routes
        Feed-routes feature class or layer.
    route_id
        Route ID to select from the feed routes.

    Returns
    -------
    Name of the selected feed-route feature layer.
    """
    lyr = f'{routes}_{route_id}'

    route_id_field = arcpy.AddFieldDelimiters(routes, "ROUTE_ID")

    sel_exp = f"{route_id_field} = {sql_text(route_id)}"
    arcpy.management.MakeFeatureLayer(in_features=routes,
                                      out_layer=lyr,
                                      where_clause=sel_exp)

    return lyr


def measure_transit_line_accuracy(agency_name: str, route_id: str, tlines: str, tsegs: str,
        feed_routes: str, dist: int | float | str) -> tuple[Any, Any, float, float]:
    """Measure transit segment proximity to a feed route at a distance.

    Selects the network transit line and its segments, selects the
    matching feed route, and identifies segments farther than ``dist``
    from that route. The match percentage is the percentage of selected
    network segments not identified as outliers. Outlier service miles
    are computed from the selected outlier segment geometry lengths.

    Parameters
    ----------
    agency_name
        Agency name associated with the network route.
    route_id
        Route ID to compare.
    tlines
        Transit-line feature class or layer.
    tsegs
        Transit-segment feature class or layer.
    feed_routes
        Feed-routes feature class or layer.
    dist
        Search distance passed to ArcPy for the spatial selection.

    Returns
    -------
    tseg_outlier_sel
        ArcPy selection of transit segments outside the distance
        threshold.
    route_sel
        ArcPy feature layer for the matching feed route.
    tseg_match_pct
        Percentage of selected transit segments within the distance
        threshold.
    outlier_srvcmi
        Total outlier segment geometry length in miles.

    Raises
    ------
    Exception
        If ArcPy fails while selecting outlier segments by location.
    ValueError
        If the network route cannot be found.
    """
    # Select network segments.
    tline_sel = select_network_lines(tlines,
                                     agency_name,
                                     route_id)
    tseg_sel = select_network_segments(tsegs, tline_sel)

    # Select feed route.
    route_sel = select_feed_route(feed_routes, route_id)

    # Select only outlier segments.
    tseg_sel = arcpy.management.SelectLayerByAttribute(in_layer_or_view=tseg_sel,
                                                       selection_type='CLEAR_SELECTION')
    tseg_sel_count = arcpy.management.GetCount(tseg_sel)[0]
    try:
        tseg_outlier_sel, _out_layers, tseg_outlier_count = arcpy.management.SelectLayerByLocation(
            in_layer=tseg_sel,
            overlap_type='WITHIN_A_DISTANCE',
            select_features=route_sel,
            search_distance=dist,
            selection_type='NEW_SELECTION',
            invert_spatial_relationship='INVERT'
        )
    except Exception as error:
        error.add_note('Selection failed: '
                       f'{arcpy.env.workspace} {tseg_sel} {route_sel} {dist}')
        raise

    # Summarize outlier segments.
    tseg_match_pct = (1 - int(tseg_outlier_count)/int(tseg_sel_count)) * 100
    tseg_outlier_len = arcpy.da.TableToNumPyArray(tseg_outlier_sel, 'SHAPE@LENGTH')
    outlier_srvcmi = tseg_outlier_len['SHAPE@LENGTH'].sum() / 5280

    return tseg_outlier_sel, route_sel, tseg_match_pct, outlier_srvcmi


def measure_transit_line_precision(agency_name: str, route_id: str, tlines: str, tsegs: str,
        feed_routes: str, gdb: str) -> dict[str, str | int | float]:
    """Measure route match percentage across distance thresholds.

    Tests distances of 12, 24, 48, 83, and 165 feet, stopping early if
    all transit segments match. It returns the result for the final
    tested distance.

    Parameters
    ----------
    agency_name
        Agency name associated with the network route.
    route_id
        Route ID to compare.
    tlines
        Transit-line feature class to load into a layer.
    tsegs
        Transit-segment feature class to load into a layer.
    feed_routes
        Feed-routes feature class to load into a layer.
    gdb
        Geodatabase used as the ArcPy workspace.

    Returns
    -------
    Measurements for the last tested threshold, with keys
    ``agency_name``, ``route_id``, ``dist``, ``tseg_match_pct``, and
    ``outlier_srvcmi``.

    Raises
    ------
    Exception
        If a worker cannot create a feature layer or an ArcPy selection
        fails.
    ValueError
        If the requested network route cannot be found.
    """
    # Distances (feet) for measuring mapmatching precision.
    precision_distances = (
        12,  # ~1 lane
        24,  # ~2 lanes
        48,  # ~4 lanes
        83,  # ~1/4 block
        165  # ~1/2 block
    )

    arcpy.env.workspace = gdb
    arcpy.env.overwriteOutput = True
    fcs = [tlines, tsegs, feed_routes]
    for fc in fcs:
        try:
            arcpy.management.MakeFeatureLayer(in_features=fc,
                                              out_layer=f'{fc}_lyr')
        except Exception as error:
            error.add_note(f'Failed to make a {fc} layer from {gdb}')
            raise 
    
    for dist in precision_distances:
        (tseg_outlier_sel, route_sel,
         tseg_match_pct, outlier_srvcmi) = measure_transit_line_accuracy(
            agency_name,
            route_id,
            f'{tlines}_lyr',
            f'{tsegs}_lyr',
            f'{feed_routes}_lyr',
            dist
        )
        result = {'agency_name': agency_name,
                  'route_id': route_id,
                  'dist': dist,
                  'tseg_match_pct': tseg_match_pct,
                  'outlier_srvcmi': outlier_srvcmi}
        if tseg_match_pct == 100:
            break

    return result


def measure_transit_line_precision_wrapper(
        job: tuple[str, str, str, str, str, str]) -> dict[str, str | int | float]:
    """Run transit-line precision measurement for one job tuple.

    Parameters
    ----------
    job
        Arguments passed to the precision measurement function.

    Returns
    -------
    The precision measurements for the job.
    """
    return measure_transit_line_precision(*job)


def verify_transit_lines(
        jobs: Sequence[tuple[str, str, str, str, str, str]]) -> list[dict[str, str | int | float]]:
    """Measure transit line precision for a collection of jobs.

    Creates a multiprocessing pool and runs the precision measurement
    function for every job.

    Parameters
    ----------
    jobs
        Precision measurement arguments containing ``agency_name``,
        ``route_id``, transit-line feature class, transit-segment
        feature class, feed-routes feature class, and geodatabase.

    Returns
    -------
    Per-job precision measurements in input order.
    """
    with multiprocessing.Pool(processes=min(os.cpu_count(), 39)) as pool:
        results = list(tqdm(pool.imap_unordered(measure_transit_line_precision_wrapper,
                                                jobs),
                            total=len(jobs),
                            desc="Verifying transit lines",
                            unit="job"))

    return results
