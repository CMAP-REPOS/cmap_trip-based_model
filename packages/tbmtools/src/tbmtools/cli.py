"""Command-line interface for executing common trip-based model tasks.

The ``tbmtools`` command provides utilities for packaging model run data
and updating transit networks.
"""

import argparse

from tbmtools.commands import update_transit
from tbmtools.data_package import run_pack_data


def main():
    """Parse command-line arguments and execute the command."""
    parser = argparse.ArgumentParser(prog="tbmtools",
                                     description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter,
                                     epilog="Thanks for using %(prog)s! :)")
    subparsers = parser.add_subparsers(title="commands",
                                       required=True)

    # Define `pack` command.
    pack_parser = subparsers.add_parser('pack',
                                        help=run_pack_data.__doc__.splitlines()[0])
    pack_parser.add_argument('--series',
                             help='path to a directory containing a series of model runs')
    pack_parser.set_defaults(func=run_pack_data)

    # Register `update-transit` command.
    update_transit.register(subparsers)

    args = parser.parse_args()
    args.func(args)
