"""Utilities for working with Emme projects and Modeller."""

from dataclasses import dataclass, field
from pathlib import Path
from typing import Any


@dataclass(frozen=True)
class Project:
    """Represent an Emme project and its Modeller tools."""

    dir: Path = Path.cwd()
    """Path to the Emme project directory. The default is the current
    working directory.
    """

    db_dir: Path = field(init=False)
    """Path to the project's ``Database`` directory."""

    modeller: Any = field(init=False)
    """Modeller instance connected to the Emme project."""

    copy_scenario: Any = field(init=False)
    """Modeller tool for copying a scenario."""

    create_extra_attribute: Any = field(init=False)
    """Modeller tool for creating extra attributes."""
    
    network_calculator: Any = field(init=False)
    """Modeller tool for network calculations."""

    export_transit_lines: Any = field(init=False)
    """Modeller tool for exporting transit lines."""

    mode_transaction: Any = field(init=False)
    """Modeller tool for applying mode transactions."""

    base_network_transaction: Any = field(init=False)
    """Modeller tool for applying base-network transactions."""

    link_shape_transaction: Any = field(init=False)
    """Modeller tool for applying link-shape transactions."""

    turn_transaction: Any = field(init=False)
    """Modeller tool for applying turn transactions."""

    vehicle_transaction: Any = field(init=False)
    """Modeller tool for applying transit-vehicle transactions."""

    create_network_field: Any = field(init=False)
    """Modeller tool for creating network fields."""

    change_database_dimensions: Any = field(init=False)
    """Modeller tool for changing database dimensions."""

    export_network_as_shapefile: Any = field(init=False)
    """Modeller tool for exporting a network as shapefiles."""

    import_from_gtfs: Any = field(init=False)
    """Modeller tool for importing GTFS data."""

    import_schedule_from_gtfs: Any = field(init=False)
    """Modeller tool for importing a GTFS schedule."""

    create_scenario: Any = field(init=False)
    """Modeller tool for creating scenarios."""

    def __post_init__(self):
        """Derive the database directory from the project directory.

        This method runs automatically after dataclass initialization
        and sets ``db_dir`` to ``dir / "Database"``.
        """
        object.__setattr__(self, "db_dir", self.dir.joinpath("Database"))

    def init_modeller(self):
        """Initialize Modeller and connect it to the Emme project.

        This method connects to the project directory configured on the
        instance and stores the resulting Modeller instance in
        ``modeller``.
        """
        object.__setattr__(self, "modeller", connect(self.dir))
    
    def init_tools(self):
        """Initialize and cache the project's Modeller tools.

        Each tool is retrieved from ``modeller`` and stored on this
        instance for use by other package modules.
        """
        object.__setattr__(self,
                           "copy_scenario",
                           self.modeller.tool('inro.emme.data.scenario.copy_scenario'))
        object.__setattr__(self,
                           "create_extra_attribute",
                           self.modeller.tool('inro.emme.data.extra_attribute.create_extra_attribute'))
        object.__setattr__(self,
                           "network_calculator",
                           self.modeller.tool('inro.emme.network_calculation.network_calculator'))
        object.__setattr__(self,
                           "export_transit_lines",
                           self.modeller.tool('inro.emme.data.network.transit.export_transit_lines'))
        object.__setattr__(self,
                           "mode_transaction",
                           self.modeller.tool('inro.emme.data.network.mode.mode_transaction'))
        object.__setattr__(self,
                           "base_network_transaction",
                           self.modeller.tool('inro.emme.data.network.base.base_network_transaction'))
        object.__setattr__(self,
                           "link_shape_transaction",
                           self.modeller.tool('inro.emme.data.network.base.link_shape_transaction'))
        object.__setattr__(self,
                           "turn_transaction",
                           self.modeller.tool('inro.emme.data.network.turn.turn_transaction'))
        object.__setattr__(self,
                           "vehicle_transaction",
                           self.modeller.tool('inro.emme.data.network.transit.vehicle_transaction'))
        object.__setattr__(self,
                           "create_network_field",
                           self.modeller.tool('inro.emme.data.network_field.create_network_field'))
        object.__setattr__(self,
                           "change_database_dimensions",
                           self.modeller.tool('inro.emme.data.database.change_database_dimensions'))
        object.__setattr__(self,
                           "export_network_as_shapefile",
                           self.modeller.tool('inro.emme.data.network.export_network_as_shapefile'))
        object.__setattr__(self,
                           "import_from_gtfs",
                           self.modeller.tool('inro.emme.data.network.transit.import_from_gtfs'))
        object.__setattr__(self,
                           "import_schedule_from_gtfs",
                           self.modeller.tool('inro.emme.data.network.transit.import_schedule_from_gtfs'))
        object.__setattr__(self,
                           "create_scenario",
                           self.modeller.tool('inro.emme.data.scenario.create_scenario'))


def connect(path: str | Path) -> Any:
    """Connect to an Emme project.

    Parameters
    ----------
    path
        Path to an Emme project file or project directory. When a
        directory is provided, the first Emme project file found
        recursively is used.

    Returns
    -------
    A Modeller instance connected to the Emme project.
    """
    import inro.emme.desktop.app as _app  # type: ignore
    import inro.modeller as _m  # type: ignore
    
    if isinstance(path, str):
        path = Path(path)
    if path.is_file():
        empfile = path
    elif path.is_dir():
        empfile = sorted(path.glob('**/*.emp'))[0]
    app = _app.start_dedicated(visible=False,
                               user_initials='CMAP',
                               project=empfile)
    modeller = _m.Modeller(app)

    return modeller


project = Project()
"""Default :class:`Project` instance for the current working
directory.
"""
