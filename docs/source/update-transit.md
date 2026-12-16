# Updating transit networks

To create updated transit line and segment tables for the MHN and MRN:
1. Review the configuration settings in \Scripts\update_transit.toml and update them if necessary.
See {py:mod}`tbmtools.core.config` for more information.
2. Execute `uv run tbmtools update-transit` from the project root, or launch
\Scripts\run_update_transit.ps1, to call {py:func}`tbmtools.commands.update_transit.run` through
the CLI.
3. Review the verification results in \output\transit_line_verification_report.csv.
4. Investigate the results further in ArcGIS Pro using the Verify Transit Network Toolbox in
\VerifyTransitNetwork\VerifyTransitNetwork.aprx. Notes can be added to
\route_verification_notes.yml. These notes will show up in the report the next time it's executed.
5. Repeat steps 1 through 4 until the verification results are acceptable.

Line and segment data tables for bus and rail are written to \output. Use MHN and MRN tools to load
these tables into the geodatabases.
* bus_lines_current.csv
* bus_segments_current.csv
* rail_lines_current.csv
* rail_segments_current.csv

## The 'update-transit' command

The `update-transit` command creates transit network data tables using GTFS feeds supplied by
transit providers. Its workflow builds an Emme scenario, loads and transforms the feeds, checks the
imported lines against the feed geometry, and exports transaction files and data tables for transit
lines and segments.

Inputs
* \Scripts\update_transit.toml
* \route_verification_notes.yml

Intermediate outputs
* \output\mrn_{year}.txt
* \Database\raw_transit_feeds\\*
* \Database\cleaned_transit_feeds\\*
* \output\network\\*
* \VerifyTransitNetwork\\*


Finished outputs
* \output\transit_line_verification_report.csv
* \output\\{bus, rail}.itinerary_{1, 2, 3, 4}
* \output\\{bus, rail}_{lines, segments}_current.csv
* \Scripts\update_transit.log

## Module diagram

The diagram shows {py:mod}`tbmtools.commands.update_transit` dependencies, and the dependencies of
subprocesses spawned by the module.

```{mermaid}
classDiagram
  namespace tbmtools {
    class project {
      <<module>>
      Project project
    }
    class utils {
        <<module>>
    }
  }
  namespace tbmtools.commands {
    class update_transit {
      <<module>>
      run()
    }
  }
  namespace tbmtools.core {
    class config {
      <<module>>
      Config config
    }
    class gtfs_scenario {
      <<module>>
    }
    class transit_feed {
      <<module>>
    }
    class verification {
      <<module>>
    }
    class transit_tables {
      <<module>>
    }
    class extract_rail_network {
      <<module>>
      main()
    }
    class verify_transit_network {
      <<module>>
      main()
    }
  }

  update_transit ..> utils : imports
  update_transit ..> gtfs_scenario: imports
  update_transit ..> transit_feed : imports
  update_transit ..> transit_tables : imports
  update_transit ..> config : imports
  update_transit ..> project : imports
  update_transit ..> extract_rail_network : launches subprocess
  update_transit ..> verify_transit_network : launches subprocess
  
  gtfs_scenario ..> config : imports
  gtfs_scenario ..> project: imports

  transit_feed ..> config : imports
  transit_feed ..> project: imports

  transit_tables ..> config : imports
  transit_tables ..> project : imports

  config ..> project : imports

  verify_transit_network ..> transit_feed : imports
  verify_transit_network ..> verification : imports
```
