# CIUI: Final Research Package Overview

Its research object is the **Canadian Investment Uncertainty Index (CIUI)**.

Start with [README.md](README.md) for the one-command RStudio run and file map.
For the precise methodology, read [docs/METHODS_AND_LIMITATIONS.md](docs/METHODS_AND_LIMITATIONS.md).
For the figure guide, read [docs/FIGURES_AND_INTERPRETATION.md](docs/FIGURES_AND_INTERPRETATION.md).
After R execution, open **`output/RUN_README.md`**, which is regenerated
on every run and displays the current index value, all component
observations/transformations/contributions, data source status and diagnostics.

The executable specification uses equal-weight Canadian EPU and Canadian WUI.
The originally proposed Canadian VIXI and BLP-based variants remain unavailable;
the EPU-WUI result is a documented working index proxy, not an approved
Canadian volatility-and-firm-survey composite.
