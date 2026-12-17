"""Load and provide transit-network update configuration.

The module reads ``Scripts/update_transit.toml`` from the active
``tbmtools`` project directory and constructs immutable configuration
values for feed paths, base-network assets, calibration rules, and model
parameters.
"""
import tomllib
from dataclasses import dataclass
from pathlib import Path
from typing import Self

from tbmtools.project import project


@dataclass(frozen=True)
class Config:
    """Update-transit configuration loaded from a TOML settings file."""

    cta_feed: Path
    """Path to the CTA GTFS feed archive."""

    metra_feed: Path
    """Path to the Metra GTFS feed archive."""

    pace_feed: Path
    """Path to the Pace GTFS feed archive."""
    
    nictd_feed: Path
    """Path to the NICTD GTFS feed archive."""

    date: str
    """Base date used to interpret the transit feeds."""

    year: int
    """Base-network model year."""

    mrn: Path
    """Path to the model rail network data."""

    highway_nodes: Path
    """Path to the highway-node transaction file."""

    highway_links: Path
    """Path to the highway-link transaction file."""

    transit_modes: Path
    """Path to the transit-mode transaction file."""

    transit_vehicles: Path
    """Path to the transit-vehicle transaction file."""

    link_shape: Path
    """Path to the link-shape transaction file."""

    missing_rail_links: tuple[tuple[int, int], ...]
    """Node pairs for rail links missing from the base network."""

    seasonal_cta: tuple[str | int, ...]
    """CTA seasonal route identifiers."""

    seasonal_pace: tuple[str | int, ...]
    """Pace seasonal route identifiers."""

    express_cta: tuple[str | int, ...]
    """CTA express route identifiers."""

    express_pace: tuple[str | int, ...]
    """Pace express route identifiers."""

    @classmethod
    def load_from_toml(cls, proj_dir: Path) -> Self:
        """Load and construct configuration settings from a TOML file.

        Parameters
        ----------
        proj_dir
            Project directory containing the
            ``Scripts/update_transit.toml`` file.

        Returns
        -------
        A configuration instance populated from the TOML settings.
        """
        with open(proj_dir.joinpath("Scripts", "update_transit.toml"), mode="rb") as f:
            settings = tomllib.load(f)

        feeds = settings["feeds"]
        base_network = settings["base network"]
        calibration = settings["calibration"]

        return cls(cta_feed=Path(feeds["cta"]),
                   metra_feed=Path(feeds["metra"]),
                   pace_feed=Path(feeds["pace"]),
                   nictd_feed=Path(feeds["nictd"]),
                   date=feeds["date"],
                   year=base_network["year"],
                   mrn=Path(base_network["mrn"]),
                   highway_nodes=Path(base_network["highway"]["nodes"]),
                   highway_links=Path(base_network["highway"]["links"]),
                   transit_modes=Path(base_network["transit"]["modes"]),
                   transit_vehicles=Path(base_network["transit"]["vehicles"]),
                   link_shape=Path(base_network["link shape"]),
                   missing_rail_links=tuple(tuple(ab)
                                            for ab in base_network["missing rail links"]),
                   seasonal_cta=tuple(calibration["seasonal"]["cta"]),
                   seasonal_pace=tuple(calibration["seasonal"]["pace"]),
                   express_cta=tuple(calibration["express"]["cta"]),
                   express_pace=tuple(calibration["express"]["pace"]))


config = Config.load_from_toml(project.dir)
"""Default :class:`Config` instance for the active project directory."""
