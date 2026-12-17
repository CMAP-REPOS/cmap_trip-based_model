"""Build and prepare an Emme scenario for GTFS transit data.

The module builds highway and rail networks, adds GTFS network fields
and extra attributes, expands Emme database capacities, and exports the
resulting transit network for verification.
"""
from pathlib import Path
from typing import Any

from tbmtools.core.config import config
from tbmtools.project import project


def build_base_network(rail_network_file: str | Path, scenario: Any) -> None:
    """Build a base network for loading GTFS information.

    Adds modes, nodes, links, turns, link shape, and transit vehicles to
    a scenario from mode transaction files, base network transaction
    files, a turn transaction file, a link-shape transaction file, and a
    transit-vehicle transaction file. Removes truck modes and adds bus
    modes to highway links according to their volume-delay functions.

    Parameters
    ----------
    rail_network_file
        Path to the rail base-network transaction file.
    scenario
        Scenario in which to build the network.
    """
    # Build highway.
    project.mode_transaction(str(project.db_dir.joinpath('data', 'modes.in')),
                             scenario=scenario)
    project.base_network_transaction(str(config.highway_nodes),
                                     scenario=scenario)
    project.base_network_transaction(str(config.highway_links),
                                     scenario=scenario)
    project.turn_transaction(str(project.db_dir.joinpath('data', 'turnp07202016.txt')),
                             revert_on_error = False,
                             scenario=scenario)
    
    # Remove truck modes -- they're unnecessary in this network and
    # conflict with auxiliary transit modes.
    truck_modes = ['T', 'h', 'm', 'l', 'b']
    network = scenario.get_network()
    for m in truck_modes:
        network.delete_mode(m, cascade=True)
    scenario.publish_network(network)
    
    # Add bus modes to highway links.
    with open(config.transit_modes, "r") as f:
        content = f.read()
    modified_content = content.replace("init", "")
    modified_transit_modes = project.dir.joinpath('output', 'tranmodes.txt')
    with open(modified_transit_modes, 'w') as f:
        f.write(modified_content)
    project.mode_transaction(str(modified_transit_modes),
                             scenario=scenario)
    network = scenario.get_network()
    for link in network.links():
        if network.mode('A') in link.modes:
            if link.volume_delay_func in [1]:
                bus_modes = ['B', 'E', 'P', 'Q', 'L']
            elif link.volume_delay_func in [2, 3, 4, 5, 7, 8]:
                bus_modes = ['E', 'Q']
            else:
                bus_modes = []
        for m in bus_modes:
            link.modes |= {network.mode(m)}  # Adds the mode to the link.
    scenario.publish_network(network)
    
    # Build rail.
    project.base_network_transaction(str(rail_network_file),
                                     scenario=scenario)
    
    # Add link shape.
    project.link_shape_transaction(str(config.link_shape),
                                   revert_on_error=False,
                                   scenario=scenario)
    
    # Add transit vehicles.
    project.vehicle_transaction(str(config.transit_vehicles),
                                scenario=scenario)


def configure_schema(scenario: Any) -> None:
    """Configure a scenario's schema to store GTFS information.

    Creates network fields and extra attributes in transit line and
    transit segment domains for storing imported GTFS data.

    Parameters
    ----------
    scenario
        Scenario whose schema will be configured for GTFS data.
    """
    # Define GTFS network fields and extra attributes.
    transit_line_fields = [('#route_name', 'route name'),
                           ('#trip_id', 'trip id'),
                           ('#agency_name', 'agency name'),
                           ('#trip_headsign', 'trip destination headsign'),
                           ('#emme_name', 'default line id')]
    transit_line_attributes = [('@bikes_allowed',
                                'bicycles allowed 0=unknown 1=yes 2=no'),
                               ('@direction', 'trip direction 0=outbound 1=inbound'),
                               ('@first_departure',
                                'first departure in mins from midnight'),
                               ('@wheelchair_access',
                                'wheelchair access 0=unknown 1=yes 2=no'),
                               ('@hdw_nt1', 'headway 12am-6am'),
                               ('@hdw_am', 'headway 6am-9am'),
                               ('@hdw_md', 'headway 9am-4pm'),
                               ('@hdw_pm', 'headway 4pm-6pm'),
                               ('@hdw_nt2', 'headway 6pm-12am')]
    transit_segment_fields = [('#stop_name', 'stop name'),
                              ('#emme_line_name', 'default line id'),
                              ('#i_fare_zone', 'fare zone at inode'),
                              ('#j_fare_zone', 'fare zone at jnode')]
    transit_segment_attributes = [('@stop_time', 'inter-service stop time'),
                                  ('@stop_count', 'number of stops on segment'),
                                  ('@split_time',
                                   'proportional travel time on segment'),
                                  ('@zfare', 'zone fare')]

    # Add GTFS network fields to transit lines.
    for fld in transit_line_fields:
        fld_name = fld[0]
        fld_desc = fld[1]
        project.create_network_field(network_field_type='TRANSIT_LINE',
                                     network_field_atype='STRING',
                                     network_field_name=fld_name,
                                     network_field_description=fld_desc,
                                     overwrite=True,
                                     scenario=scenario)

    # Add GTFS network fields to transit segments.
    for fld in transit_segment_fields:
        fld_name = fld[0]
        fld_desc = fld[1]
        project.create_network_field(network_field_type='TRANSIT_SEGMENT',
                                     network_field_atype='STRING',
                                     network_field_name=fld_name,
                                     network_field_description=fld_desc,
                                     overwrite=True,
                                     scenario=scenario)

    # Add GTFS extra attributes to transit lines.
    for attr in transit_line_attributes:
        attr_name = attr[0]
        attr_desc = attr[1]
        project.create_extra_attribute(extra_attribute_type='TRANSIT_LINE',
                                       extra_attribute_name=attr_name,
                                       extra_attribute_description=attr_desc,
                                       overwrite=True,
                                       scenario=scenario)

    # Add GTFS extra attributes to transit segments.
    for attr in transit_segment_attributes:
        attr_name = attr[0]
        attr_desc = attr[1]
        project.create_extra_attribute(extra_attribute_type='TRANSIT_SEGMENT',
                                       extra_attribute_name=attr_name,
                                       extra_attribute_description=attr_desc,
                                       overwrite=True,
                                       scenario=scenario)


def modify_database(emmebank: Any) -> None:
    """Increase database dimensions to accommodate GTFS data.

    Raises the transit-line, transit-segment, and extra-attribute-value
    limits to at least 40,000, 2,000,000, and 20,000,000, respectively.
    Database dimensions are changed only if one or more current limits
    are below these thresholds.

    Parameters
    ----------
    emmebank
        Emme database whose dimensions may need to be increased.
    """
    dims = emmebank.dimensions
    new_dims = False
    if dims['transit_lines'] < 40000:
        dims['transit_lines'] = 40000
        new_dims = True
    if dims['transit_segments'] < 2000000:
        dims['transit_segments'] = 2000000
        new_dims = True
    if dims['extra_attribute_values'] < 20000000:
        dims['extra_attribute_values'] = 20000000
        new_dims = True
    if new_dims:
        project.change_database_dimensions(emmebank_dimensions=dims,
                                           keep_backup=False)


def export_network(scenario: Any) -> Path:
    """Export the transit network for a scenario.

    The scenario network is exported as a shapefile.

    Parameters
    ----------
    scenario
        Scenario whose transit network is exported and checked.

    Returns
    -------
    Path to the parent directory of the exported shapefiles.
    """
    network_shp_dir = project.dir.joinpath('output', 'network')
    project.export_network_as_shapefile(export_path=network_shp_dir,
                                        transit_shapes='LINES_AND_SEGMENTS',
                                        scenario=scenario)

    return network_shp_dir
