# CCUI v1 archive

These are historical copies from main commit `1f68522`. The v1 index combines
four consumer survey indicators (50%), economic policy uncertainty (25%) and
Google Trends (25%). This is distinct from the 50/50 old-series reconstruction
used by the v2 comparison.

The original scripts and results are preserved as they were, including their
historical paths and dependencies. **Do not run the archived scripts as-is**:
they can read from or overwrite the active `CCUI/data` and `CCUI/output`
locations. The archive is not yet a self-contained runnable pipeline.

The saved forecast tables and figures evaluate the historical v1 inputs, not
the household-risk v2 index.

`README_original.md` and `tests/test_ccui.R` preserve older project-starter
material from the same commit, not the documented v1 formula. They reference
placeholder scripts and data that are not present, and are not runnable.
