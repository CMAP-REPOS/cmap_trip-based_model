"""Extract a year-specific rail network and write Emme transaction file.

The script selects rail links and associated nodes from an MRN
geodatabase using ArcGIS, then formats the selected features as an Emme
network transaction file. Run it with ``--mrn`` and ``--year`` to
specify the source geodatabase and base-network year.
"""

import argparse
import ast
from pathlib import Path

import arcpy  # type: ignore
import pandas as pd


def filter_mrn(gdb: str | Path, year: int,
        missing_rail_links: tuple[tuple[int, int], ...]) -> tuple[pd.DataFrame, pd.DataFrame]:
    """Select the rail links and nodes for a base-network year.

    Selects links shared with the rail runs, adds configured missing
    links, and incorporates qualifying completed future links. Links
    replaced by those future links are removed. Nodes intersecting the
    resulting links are also selected.

    Parameters
    ----------
    gdb
        Path to the MRN geodatabase.
    year
        Base-network year. Future links are included when their
        completion year is no later than this year and their scenario is
        not ``'9'``.
    missing_rail_links
        Rail links that must be included despite not intersecting the
        configured rail runs.

    Returns
    -------
    node_df
        Selected node attributes: ``NODE``, ``POINT_X``, ``POINT_Y``,
        and ``LABEL``.
    link_df
        Selected link attributes: ``ANODE``, ``BNODE``, ``MILES``,
        ``DIRECTIONS``, ``MODES1``, and ``MODES2``.
    """
    # Work in the GDB.
    arcpy.env.workspace = gdb

    # Make feature layers from feature classes.
    feature_classes = ["railnet/railnet_arc",
                       "railnet/railnet_node",
                       "railnet/future"]
    feature_layers = ["arc_lyr", "node_lyr", "future_lyr"]
    for fc, lyr in list(zip(feature_classes, feature_layers)):
        arcpy.management.Delete(lyr)
        arcpy.management.MakeFeatureLayer(fc, lyr)

    # Select current links.
    arcpy.management.SelectLayerByLocation("arc_lyr",
                                           "SHARE_A_LINE_SEGMENT_WITH",
                                           "railnet/all_runs")
    
    # Add links missing due to misalignment between railnet_arc and
    # all_runs MRN feature classes.
    for ab in missing_rail_links:
        arcpy.management.SelectLayerByAttribute('arc_lyr',
                                                'ADD_TO_SELECTION',
                                                f'ANODE = {ab[0]} And BNODE = {ab[1]}')

    # Add completed links from future.
    arcpy.management.SelectLayerByAttribute("future_lyr",
                                            where_clause=(f"COMPLETION_YEAR <= {year} "
                                                          "AND SCENARIO <> '9'"))
    arcpy.management.SelectLayerByLocation("arc_lyr",
                                           "SHARE_A_LINE_SEGMENT_WITH",
                                           "future_lyr",
                                           selection_type="ADD_TO_SELECTION")

    # Remove links replaced by completed future links.
    arcpy.management.AddJoin("future_lyr", "TR_LINE", "future_itin", "TR_LINE")
    past_links = []
    with arcpy.da.SearchCursor("future_lyr", ["future.ACTION",
                                              "future_itin.ITIN_A",
                                              "future_itin.ITIN_B"]) as cursor:
        for row in cursor:
            action = row[0]
            itin_a = row[1]
            itin_b = row[2]
            if action in [7]:
                past_links += [(itin_a, itin_b), (itin_b, itin_a)]
    for ab in list(set(past_links)):
        arcpy.management.SelectLayerByAttribute("arc_lyr",
                                                "REMOVE_FROM_SELECTION",
                                                f"ANODE = {ab[0]} AND BNODE = {ab[1]}")

    # Select nodes of remaining selected links.
    arcpy.management.SelectLayerByLocation("node_lyr",
                                           "INTERSECT",
                                           "arc_lyr")
    node_fields = ["NODE", "POINT_X", "POINT_Y", "LABEL"]
    link_fields = ["ANODE", "BNODE", "MILES", "DIRECTIONS", "MODES1", "MODES2"]
    node_array = arcpy.da.FeatureClassToNumPyArray("node_lyr", node_fields)
    link_array = arcpy.da.FeatureClassToNumPyArray("arc_lyr", link_fields)
    node_df = pd.DataFrame(node_array)
    link_df = pd.DataFrame(link_array)

    return node_df, link_df


def write_transaction_file(node_df: pd.DataFrame, link_df: pd.DataFrame, out_file: Path) -> Path:
    """Write Emme base network transaction file from MRN feature data.

    Formats the node and link records as Emme transaction sections. For
    links with more than one direction, a reverse-direction record is
    also written. The output directory is created if it does not already
    exist.

    Parameters
    ----------
    node_df
        Node attributes with ``NODE``, ``POINT_X``, ``POINT_Y``, and
        ``LABEL`` columns.
    link_df
        Link attributes with ``ANODE``, ``BNODE``, ``MILES``,
        ``DIRECTIONS``, ``MODES1``, and ``MODES2`` columns.
    out_file
        Destination path for the transaction file.

    Returns
    -------
    The destination path of the written transaction file.
    """
    # Format node records.
    node = node_df.loc[:, ['NODE', 'POINT_X', 'POINT_Y', 'LABEL']]
    node = node.rename(columns={'NODE': 'i',
                                'POINT_X': 'xi',
                                'POINT_Y': 'yi',
                                'LABEL': 'lab'})
    node['ui1'] = 0
    node['ui2'] = 0
    node['ui3'] = 0
    node['update'] = 'a'
    node['centroid'] = ''
    node = node.loc[:,
                    ['update', 'centroid', 'i', 'xi', 'yi', 'ui1', 'ui2', 'ui3', 'lab']]

    # Format link records.
    link = link_df.loc[:, ['ANODE', 'BNODE', 'MILES', 'MODES1']]
    link = link.rename(columns={'ANODE': 'i',
                                'BNODE': 'j',
                                'MILES': 'length',
                                'MODES1': 'modes'})
    rlink = link_df.loc[link_df['DIRECTIONS'] > 1,
                        ['BNODE', 'ANODE', 'MILES', 'MODES2']]
    rlink = rlink.rename(columns={'BNODE': 'i',
                                  'ANODE': 'j',
                                  'MILES': 'length',
                                  'MODES2': 'modes'})
    link = pd.concat([link, rlink])
    link['type'] = 1
    link['lanes'] = 0
    link['vdf'] = 1
    link['update'] = 'a'
    link = link.loc[:, ['update', 'i', 'j', 'length', 'modes', 'type', 'lanes', 'vdf']]

    # Write node section to file.
    out_file.parent.mkdir(exist_ok=True)
    with open(out_file, 'w') as f:
        f.write('t nodes\n')
        f.write('c update centroid i xi yi ui1 ui2 ui3 lab\n')
    node.to_csv(out_file,
                sep=' ',
                header=False,
                index=False,
                mode='a')

    # Write link section to file.
    with open(out_file, 'a') as f:
        f.write('t links\n')
        f.write('c update i j length modes type lanes vdf\n')
    link.to_csv(out_file,
                sep=' ',
                header=False,
                index=False,
                mode='a')
    with open(out_file, 'r') as f:
        content = f.read()
    modified_content = content.replace('"', '')
    with open(out_file, 'w') as f:
        f.write(modified_content)

    return out_file


def parse_tuple_of_tuples(val: str) -> tuple[tuple[int, int], ...]:
    """Parse a tuple of two-integer tuples from an argparse value.

    Parameters
    ----------
    val
        Python literal string representing a tuple of tuples.

    Returns
    -------
    The parsed tuple of tuples.

    Raises
    ------
    argparse.ArgumentTypeError
        If the value is not a valid tuple of tuples.
    """
    try:
        
        # Safely evaluate the string as a Python literal structure
        parsed = ast.literal_eval(val)
        
        # Validate that it is a tuple containing other tuples
        if isinstance(parsed, tuple) and all(isinstance(item, tuple) for item in parsed):
            return parsed
        raise argparse.ArgumentTypeError("Input must be a tuple of tuples (e.g., '((1,2),(3,4))')")
    except (ValueError, SyntaxError):
        raise argparse.ArgumentTypeError(f"Invalid Python literal structure: {val}")


def parse_args(argv: list[str] | None = None) -> argparse.Namespace:
    """Parse command-line arguments for rail network extraction.

    Parameters
    ----------
    argv
        Arguments to parse. If omitted, arguments are read from
        ``sys.argv``.

    Returns
    -------
    Parsed rail network extraction arguments.
    """
    parser = argparse.ArgumentParser()
    parser.add_argument('--mrn',
                        type=Path,
                        help='path to MRN geodatabase')
    parser.add_argument('--year',
                        type=int,
                        help='year of base network to generate')
    parser.add_argument('--missing-rail-links',
                        type=parse_tuple_of_tuples,
                        help='ANODE, BNODE of links that are filtered out due to MRN error')
    parser.add_argument('--out-file',
                        type=Path,
                        help='path of output transaction file')

    return parser.parse_args(argv)


def main() -> None:
    """Parse command-line arguments and generate the rail network file.

    Reads the MRN geodatabase path and base-network year from ``--mrn``
    and ``--year``, respectively. Writes the transaction file to the
    project's ``output/mrn_<year>.txt`` path.
    """
    args = parse_args()
    
    # Create rail base network transaction file.
    node_df, link_df = filter_mrn(args.mrn, args.year, args.missing_rail_links)
    write_transaction_file(node_df, link_df, args.out_file)


if __name__ == "__main__":
    main()
