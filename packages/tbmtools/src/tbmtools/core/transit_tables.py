"""Transform GTFS transit scenarios and export Emme transit data tables.

The module recodes route IDs, transfers stop and fare attributes,
calculates time-of-day values, transforms transit networks, and exports
itineraries and tabular network data.
"""

import logging
import statistics
from collections.abc import Iterable
from pathlib import Path
from typing import Any

import geopandas as gpd
from inro.emme.desktop.worksheet import Column  # type: ignore

from tbmtools.core.config import config
from tbmtools.project import project

logger = logging.getLogger("update-transit")

cta_rail_route_id_codes = [('Blue','bl'),
                           ('Brn', 'br'),
                           ('Org', 'or'),
                           ('Pink', 'pk'),
                           ('P', 'pr'),
                           ('Red', 'rd'),
                           ('Y', 'ye')]

metra_route_id_codes = [('BNSF', 'bn'),
                        ('HC', 'hc'),
                        ('MD-N', 'mn'),
                        ('MD-W', 'mw'),
                        ('ME', 'me'),
                        ('NCS', 'nc'),
                        ('RI', 'ri'),
                        ('SWS', 'sw'),
                        ('UP-N', 'un'),
                        ('UP-NW', 'nw'),
                        ('UP-W', 'uw')]

nictd_route_id_codes = [('so_shore', 'ss'),
                        ('Lakeshore', 'ss'),
                        ('mo_co', 'mc'),
                        ('Monon', 'mc')]

transit_tod_hours = {'1': list(range(18, 24)) + list(range(6)),
                     '2': list(range(6, 9)),
                     '3': list(range(9, 16)),
                     '4': list(range(16, 18))}

network_modes = {'bus': 'BEPQL',
                 'rail': 'CM'}

transit_periods = ['nt', 'am', 'md', 'pm']

bus_line_table_schema = {'transit_line': 'line',
                         'description': 'description',
                         'mode': 'mode',
                         'vehicle_type': 'veh',
                         'headway': 'hdw',
                         'speed': 'speed',
                         'route_id': '#route_name',
                         'longname': '#route_name',
                         'direction': '@direction',
                         'terminal': '#trip_headsign',
                         'start': '@first_departure',
                         'starthour': '@first_departure / 60',
                         'am_share': '""',
                         'feedline': '#trip_id'}

bus_segment_table_schema = {'transit_line': 'line',
                            'itin_a': 'i',
                            'itin_b': 'j',
                            'abb': '""',
                            'itin_order': 'segno',
                            'layover': 'isLast * lay1',
                            'dwell_code': 'not(isJStop)',
                            'zone_fare': '@zfare',
                            'line_serv_time': 'us3',
                            'ttf': 'ttf',
                            'link_stops': '#stop_name',
                            'imputed': '""',
                            'dep_time': '@stop_departure',
                            'arr_time': '@stop_arrival',
                            'f_meas': '""',
                            't_meas': '""'}

rail_line_table_schema = {'tr_line': 'line',
                          'description': 'description',
                          'mode': 'mode',
                          'veh_type': 'veh',
                          'headway': 'hdw',
                          'speed': 'speed',
                          'feedline': '#trip_id',
                          'route_id': '#route_name',
                          'longname': '#route_name',
                          'direction': '@direction',
                          'terminal': '#trip_headsign',
                          'start': '@first_departure',
                          'starthour': '@first_departure / 60',
                          'am_share': '""'}

rail_segment_table_schema = {'tr_line': 'line',
                             'f_meas': '""',
                             't_meas': '""',
                             'itin_a': 'i',
                             'itin_b': 'j',
                             'it_order': 'segno',
                             'layover': 'isLast * lay1',
                             'dw_code': 'not(isJStop)',
                             'zn_fare': '@zfare',
                             'trv_time': 'us3',
                             'dep_time': '@stop_departure',
                             'arr_time': '@stop_arrival',
                             'imputed': '""'}


def recode_transit_line_ids(scenario: Any) -> None:
    """Recode transit-line IDs using mode and route identifiers.

    Rail IDs include a configured route code; other IDs are based on the
    lower-case mode ID. Numeric suffixes are assigned per generated
    prefix, beginning at 400 for rail and 50000 for other modes.
    Publishes the modified network to the scenario.

    Parameters
    ----------
    scenario
        Scenario containing the transit lines to recode.
    """

    def green_line_branch_code(transit_line):
        branch_code_by_branch_stop_name = {"Ashland/63rd": "ga",
                                           "East 63rd-Cottage Grove": "gc"}
        branch_stop_names = list(branch_code_by_branch_stop_name.keys())

        # Select stop names.
        stop_names = [transit_segment["#stop_name"]
                      for transit_segment in transit_line.segments(include_hidden=True)]

        # Filter for branch stops.
        stop_names = [stop_name
                      for stop_name in stop_names
                      if any(branch_stop_name in stop_name
                             for branch_stop_name in branch_stop_names)]

        # Verify that one stop remains.
        if len(stop_names) != 1:
            raise ValueError("Unable to determine Green Line branch for "
                             f"transit_line.id={transit_line.id} from "
                             f"stop_names={stop_names}.")

        # Get the branch code for that stop.
        for branch_stop_name, branch_code in branch_code_by_branch_stop_name.items():
            if branch_stop_name in stop_names[0]:
                code = branch_code

        return code

    route_id_code = dict(cta_rail_route_id_codes
                         + metra_route_id_codes
                         + nictd_route_id_codes)
    id_numbers = {}
    network = scenario.get_network()
    for transit_line in network.transit_lines():
        if transit_line.mode.id in ['C', 'M']:
            route_id = transit_line['#route_name'].split(' - ')[0]
            if route_id == "G":
                route_code = green_line_branch_code(transit_line)
            else:
                route_code = route_id_code[route_id]
            id_characters = transit_line.mode.id.lower() + route_code
            if id_characters in id_numbers:
                id_numbers[id_characters] += 1
            else:
                id_numbers[id_characters] = 400
        else:
            id_characters = transit_line.mode.id.lower()
            if id_characters in id_numbers:
                id_numbers[id_characters] += 1
            else:
                id_numbers[id_characters] = 50000
        transit_line.id = id_characters + str(id_numbers[id_characters])
    scenario.publish_network(network)


def transfer_segment_data(transformed_gtfs_scenario: Any) -> None:
    """Transfer stop times and service times to segment fields.

    Creates ``@stop_arrival`` and ``@stop_departure`` and copies the
    corresponding values from ``us1`` and ``us2``. Copies ``us3`` to
    ``@stop_time`` and to ``us1`` for all transit segments.

    Parameters
    ----------
    transformed_gtfs_scenario
        Transformed scenario whose transit-segment data will be updated.
    """
    # Copy stop arrival time from us1.
    project.create_extra_attribute(
        extra_attribute_type='TRANSIT_SEGMENT',
        extra_attribute_name='@stop_arrival',
        extra_attribute_description='arrival time (seconds after midnight)',
        overwrite=True,
        scenario=transformed_gtfs_scenario
    )
    project.network_calculator(specification={'type': 'NETWORK_CALCULATION',
                                              'result': '@stop_arrival',
                                              'expression': 'us1',
                                              'selections': {'transit_line': 'all',
                                                             'link': 'all'}},
                               scenario=transformed_gtfs_scenario)

    # Copy stop departure time from us2.
    project.create_extra_attribute(
        extra_attribute_type='TRANSIT_SEGMENT',
        extra_attribute_name='@stop_departure',
        extra_attribute_description='departure time (seconds after midnight)',
        overwrite=True,
        scenario=transformed_gtfs_scenario
    )
    project.network_calculator(specification={'type': 'NETWORK_CALCULATION',
                                              'result': '@stop_departure',
                                              'expression': 'us2',
                                              'selections': {'transit_line': 'all',
                                                             'link': 'all'}},
                               scenario=transformed_gtfs_scenario)

    # Copy inter-stop service time from us3.
    project.network_calculator(specification={'type': 'NETWORK_CALCULATION',
                                              'result': '@stop_time',
                                              'expression': 'us3',
                                              'selections': {'transit_line': 'all',
                                                             'link': 'all'}},
                               scenario=transformed_gtfs_scenario)

    # Copy inter-stop service time to us1.
    project.network_calculator(specification={'type': 'NETWORK_CALCULATION',
                                              'result': 'us1',
                                              'expression': 'us3',
                                              'selections': {'transit_line': 'all',
                                                             'link': 'all'}},
                               scenario=transformed_gtfs_scenario)


def compute_transit_line_tod(scenario: Any) -> None:
    """Assign each transit line a time-of-day code.

    Creates ``@stop_departure_hour`` and ``@transit_tod`` attributes,
    assigns each segment's departure hour, and sets each line's
    time-of-day code to the statistical mode of its segment periods.
    Period-to-hour mappings are defined by ``transit_tod_hours``.
    Publishes the modified network.

    Parameters
    ----------
    scenario
        Scenario containing transit lines and segment stop-departure
        times.
    """
    scenario.create_extra_attribute(type='TRANSIT_SEGMENT',
                                    id='@stop_departure_hour')
    scenario.create_extra_attribute(type='TRANSIT_LINE',
                                    id='@transit_tod')
    network = scenario.get_network()
    for transit_line in network.transit_lines():
        segment_hours = []
        for transit_segment in transit_line.segments():
            transit_segment['@stop_departure_hour'] = int(transit_segment['@stop_departure']/3600)
            segment_hours.append(transit_segment['@stop_departure_hour'])
        segment_tods = []
        for hour in segment_hours:
            for tod, tod_hours in transit_tod_hours.items():
                if hour in tod_hours:
                    segment_tods.append(tod)
        line_tod = statistics.mode(segment_tods)
        transit_line['@transit_tod'] = int(line_tod)
    scenario.publish_network(network)


def compute_metra_segment_fares(scenario: Any, gdb: str | Path) -> None:
    """Calculate and assign fares for Metra transit segments.

    Reads station-to-fare-zone assignments from the ``station_zone``
    layer and monthly fares from the ``zone_fare`` layer in ``gdb``. For
    Metra lines other than SSL services, assigns a fare when a segment
    crosses fare zones. Publishes the modified network.

    Parameters
    ----------
    scenario
        Scenario containing Metra transit lines and segments.
    gdb
        Geodatabase containing the ``station_zone`` and ``zone_fare``
        layers.
    """
    # Read fare zones and nodes into a dictionary.
    fare_zone_nodes = {}
    station_zone_tbl = gpd.read_file(gdb, layer="station_zone")
    for index, row in station_zone_tbl.iterrows():
        fare_zone = row["fare_zone"]
        node = row["node"]
        if fare_zone in fare_zone_nodes:
            fare_zone_nodes[fare_zone] += [node]
        else:
            fare_zone_nodes[fare_zone] = [node]

    # Read monthly zonal fares into a dictionary.
    zone_fares = {}
    zone_fare_tbl = gpd.read_file(gdb, layer="zone_fare")
    for index, row in zone_fare_tbl.iterrows():
        dest_zone = row["destination_zone"]
        monthly_fare_from_a = row["monthly"]
        zone_fares[dest_zone] = monthly_fare_from_a

    # Update @zfare for Metra segments.
    network = scenario.get_network()
    for transit_line in network.transit_lines():
        if transit_line.mode.id == 'M' and not transit_line.description.startswith('SSL'):
            i_fare_zone = None
            j_fare_zone = None
            for segment in transit_line.segments():
                for fare_zone, nodes in fare_zone_nodes.items():
                    if segment.i_node.id in nodes:
                        i_fare_zone = fare_zone
                    if segment.j_node.id in nodes:
                        j_fare_zone = fare_zone
                if i_fare_zone != j_fare_zone and j_fare_zone is not None:
                    marginal_fare = abs(zone_fares[i_fare_zone] - zone_fares[j_fare_zone])
                    segment['@zfare'] = marginal_fare * 100 / 40
    scenario.publish_network(network)


def transform_network(transformed_gtfs_scenario: Any, trip_aggregation: bool) -> None:
    """Transform the copied GTFS network for itinerary and table export.

    Recodes transit-line IDs, transfers segment data, and either
    combines night headways for trip-aggregated service or computes line
    time-of-day codes. It also assigns Metra segment fares, copies zone
    fares to ``us2``, and sets line layover and segment dwell times.

    Parameters
    ----------
    transformed_gtfs_scenario
        Scenario to transform.
    trip_aggregation
        If ``True``, calculate a combined night headway; otherwise,
        calculate a time-of-day code for each transit line.
    """
    # Transform line IDs.
    recode_transit_line_ids(transformed_gtfs_scenario)
    transfer_segment_data(transformed_gtfs_scenario)

    # If trips are aggregated, combine night headways. Otherwise, add
    # transit TOD to each trip.
    if trip_aggregation:
        transformed_gtfs_scenario.create_extra_attribute(type='TRANSIT_LINE', id='@hdw_nt')
        project.network_calculator(
            specification={
                'type': 'NETWORK_CALCULATION',
                'result': '@hdw_nt',
                'expression': ('999 .min. (720 / (((@hdw_nt1 < 999) * (360 / @hdw_nt1))'
                               '+ ((@hdw_nt2 < 999) * (360 / @hdw_nt2))))'),
                'selections': {'transit_line': 'all'}
            },
            scenario=transformed_gtfs_scenario
        )
    else:
        compute_transit_line_tod(transformed_gtfs_scenario)

    # Add fares to Metra segments.
    compute_metra_segment_fares(transformed_gtfs_scenario, gdb=config.mrn)

    # Copy zone fare to us2.
    project.network_calculator(specification={'type': 'NETWORK_CALCULATION',
                                              'result': 'us2',
                                              'expression': '@zfare',
                                              'selections': {'transit_line': 'all',
                                                             'link': 'all'}},
                               scenario=transformed_gtfs_scenario)

    # Set layover and dwell time.
    network = transformed_gtfs_scenario.get_network()
    for transit_line in network.transit_lines():
        transit_line.layover_time = 3
        for segment in transit_line.segments():
            if segment.allow_alightings or segment.allow_boardings:
                segment.dwell_time = 0.01
    transformed_gtfs_scenario.publish_network(network)


def export_itineraries(transit_networks: Iterable[str], trip_aggregation: bool,
        transformed_gtfs_scenario: Any) -> None:
    """Export transit-line itineraries for each network and time period.

    Uses the mode groups in ``network_modes`` and exports one
    itinerary file per network and period. For trip-aggregated service,
    the period headway attribute is copied to ``hdw`` before export;
    otherwise, lines are selected by their ``@transit_tod`` value.

    Parameters
    ----------
    transit_networks
        Network names, such as ``"bus"`` and ``"rail"``.
    trip_aggregation
        Whether to select and export lines using aggregated headways.
    transformed_gtfs_scenario
        Scenario containing the transformed transit network.
    """
    for network in transit_networks:
        modes = network_modes[network]
        for tod in range(1, 5):
            if trip_aggregation:

                # Copy TOD headway to hdw.
                project.network_calculator(
                    specification={'type': 'NETWORK_CALCULATION',
                                   'result': 'hdw',
                                   'expression': f'@hdw_{transit_periods[tod - 1]}',
                                   'selections': {'transit_line': 'all'}},
                    scenario=transformed_gtfs_scenario
                )
                project.export_transit_lines(
                    selection=f'mode={modes} and hdw=0,720',
                    export_file=str(project.dir.joinpath('output', f'{network}.itinerary_{tod}')),
                    scenario=transformed_gtfs_scenario,
                    include_first_hidden_data=False
                )
            else:
                project.export_transit_lines(
                    selection=f'mode={modes} and @transit_tod={tod}',
                    export_file=str(project.dir.joinpath('output', f'{network}.itinerary_{tod}')),
                    scenario=transformed_gtfs_scenario,
                    include_first_hidden_data=False
                )


def export_data_tables(transformed_gtfs_scenario: Any, transit_network: str) -> None:
    """Export the current transit-line and segment tables to CSV.

    Sets the transformed scenario as the primary scenario, configures a
    network table using the bus or rail schema, and exports line and
    segment data to separate CSV files in the project output directory.
    Integer fields are assigned integer data types before export.

    Parameters
    ----------
    transformed_gtfs_scenario
        Scenario from which the transit tables are exported.
    transit_network
        Network schema to export; must be a key in the bus/rail table
        specification (``"bus"`` or ``"rail"``).
    """
    project.modeller.desktop.data_explorer().replace_primary_scenario(transformed_gtfs_scenario)

    tbl_specs = {"bus": {"filter": 'match("BEPQL", mode)',
                         "schema": {"line": bus_line_table_schema,
                                    "segment": bus_segment_table_schema},
                         "integer_fields": {"line": ['vehicle_type', 'direction'],
                                            "segment": ['itin_a',
                                                        'itin_b',
                                                        'itin_order',
                                                        'layover',
                                                        'dwell_code',
                                                        'ttf']}},
                 "rail": {"filter": 'match("CM", mode)',
                          "schema": {"line": rail_line_table_schema,
                                     "segment": rail_segment_table_schema},
                          "integer_fields": {"line": ['veh_type', 'direction'],
                                             "segment": ['itin_a',
                                                         'itin_b',
                                                         'it_order',
                                                         'layover',
                                                         'dw_code']}}}

    logger.info(f"Exporting {transit_network} data tables")

    line_table = project.modeller.desktop.project.new_network_table(type='TRANSIT_LINE')
    line_table.par('Filter').set(tbl_specs[transit_network]["filter"])
    for n, (field, attribute) in enumerate(tbl_specs[transit_network]["schema"]["line"].items()):
        column = Column()
        column.name = field
        column.expression = attribute
        line_table.add_column(index=n, column_settings=column)
    line_data = line_table.get_data()
    for attribute in line_data.attributes():
        if attribute.name in tbl_specs[transit_network]["integer_fields"]["line"]:
            attribute.change_atype('INTEGER')
    line_data.export_to_csv(filename=str(project.dir.joinpath('output',
                                                              f'{transit_network}_lines_current.csv')),
                            separator=',')

    segments_table = project.modeller.desktop.project.new_network_table(type='TRANSIT_SEGMENT')
    segments_table.par('Filter').set(f'{tbl_specs[transit_network]["filter"]} && not(isHidden)')
    for n, (field, attribute) in enumerate(
            tbl_specs[transit_network]["schema"]["segment"].items()):
        column = Column()
        column.name = field
        column.expression = attribute
        segments_table.add_column(index=n, column_settings=column)
    segments_data = segments_table.get_data()
    for attribute in segments_data.attributes():
        if attribute.name in tbl_specs[transit_network]["integer_fields"]["segment"]:
            attribute.change_atype('INTEGER')
    segments_data.export_to_csv(
        filename=str(project.dir.joinpath('output', f'{transit_network}_segments_current.csv')),
        separator=','
    )
