# Updating transit networks

To update transit networks in the MHN and MRN:
1. Review configuration settings in \Scripts\transit_update.toml and
update them if necessary.
2. Execute `uv run tbmtools update-transit` to run
[](./tbmtools.md#tbmtoolscommandsupdate_transit).
3. Review the verification results in
\output\transit_line_verification_report.csv.
4. Investigate the results further using the Verify Transit Network
Toolbox in \VerifyTransitNetwork\VerifyTransitNetwork.aprx. Notes can be
added to \route_verification_notes.yml. These notes will show up in the
report the next time it's executed.
5. Repeat steps 1 through 4 until the verification results are
acceptable.

Line and segment data tables for bus and rail are written to
\output. Use MHN and MRN tools to load these tables into the
geodatabases.
* bus_lines_current.csv
* bus_segments_current.csv
* rail_lines_current.csv
* rail_segments_current.csv

## `update-transit`

The transit subpackage updates the model's transit network from agency GTFS
feeds. Its workflow builds an Emme scenario, loads and transforms the feeds,
checks the imported lines against the feed geometry, and exports transit
itineraries and data tables.

```{mermaid}
flowchart TD
    cli["tbmtools update"] --> update["update.py<br/>run"]
    update --> config["config.py<br/>project settings and Emme"]
    update --> rail["extract_rail_network.py<br/>filter MRN and write base-network file"]
    rail --> basefile["Rail base-network transaction file"]
    update --> clean["transit_feed.py<br/>clean agency GTFS feeds"]
    clean --> feeds["Cleaned GTFS feeds"]

    update --> setup["gtfs_scenario.py<br/>build scenario 900, configure schema,<br/>resize Emme database"]
    basefile --> setup
    setup --> load["transit_feed.py<br/>load feeds into scenario"]
    feeds --> load
    load --> scenario["GTFS transit network<br/>scenario 900"]

    scenario --> verify["update.py<br/>export network and launch verifier"]
    feeds --> verify
    verify --> verifier["verify_transit_network.py<br/>prepare ArcGIS project and jobs"]
    verifier --> analysis["verification.py<br/>compare network lines to feed routes"]
    analysis --> report["Transit line verification CSV"]

    scenario --> tables["transit_tables.py<br/>transform network and export outputs"]
    tables --> outputs["Transit itineraries and data tables"]
    config -. settings and Modeller access .-> update
    config -. settings and Modeller access .-> rail
    config -. settings and Modeller access .-> clean
    config -. settings and Modeller access .-> setup
    config -. settings and Modeller access .-> load
    config -. settings and Modeller access .-> tables
```

### Module responsibilities

| Module | Responsibility |
| --- | --- |
| `update` | Orchestrates the transit update command and its subprocesses. |
| `config` | Reads `Scripts/transit_update.toml`, resolves project paths, and initializes Emme Modeller. |
| `extract_rail_network` | Selects the year-specific rail network from the MRN geodatabase and writes an Emme transaction file. |
| `gtfs_scenario` | Builds the base network and prepares scenario schema and database capacity for GTFS imports. |
| `transit_feed` | Cleans agency feed files, classifies routes, and imports feeds into the scenario. |
| `verify_transit_network` | Prepares the ArcGIS verification project, runs route checks, and writes the report. |
| `verification` | Performs per-route network/feed geometry comparisons in worker processes. |
| `transit_tables` | Transforms the imported network and exports itineraries and model data tables. |
