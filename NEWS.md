# PSPclean (development version)

* BC PSP data now come from the original source, the BC Forest Analysis and Inventory Branch (FAIB) plot compilation (`faib_header`, `faib_sample_byvisit`, `faib_plot_header` and `faib_tree_detail`), instead of a preprocessed copy. `prepInputsBCPSP()` returns the four raw tables, and `dataPurification_BCPSP()` takes them as `siteHeaderRaw`, `visitHeaderRaw` and `plotHeaderRaw` (replacing `plotHeaderDataRaw`). Plot IDs are now `"BCPSP"` plus the FAIB `SITE_IDENTIFIER`, and plots now have longitude and latitude directly (no UTM conversion). Stand age is the inventory age projected to the measurement year (`PROJ_AGE_ADJ`); plots without a positive age are dropped. Trees of multi-plot sites are pooled, and small-tree subplots are excluded as before. **The set of plots changes, so climate must be retrieved again.**

* New `trackPlotLocations()` lists the plots that are new, moved or removed relative to an earlier run, because climate must be retrieved again for them. `dataPurification_BCPSP()` returns the BC `plotLocations` and, given `previousLocations`, the `locationChanges`; `getPSP()` passes them on as `BCplotLocations` (new argument `previousBCLocations`).

* `getPSP()` gains `tidyPlots` (default `TRUE`, no change). With `FALSE` it skips the tree and plot quality-control steps so no plot is dropped by them; used to extract climate for every plot.

* New example script `data-raw/climate_extraction.Rmd` (not part of the built package) extracts observed annual and seasonal climate with climr for every plot and year between its first and last measurement. It uses both `climatena` and `mswx.blend` (the latter fills gaps in the former, e.g. eastern Canada): the mean where both exist, otherwise whichever exists, with a `SOURCE` column. Plots are not moved; plots or years with no valid climate stay `NA`.

* `prepPSP_climateNA()` no longer fails when filling missing elevation from the DEM.

* `prepInputsNFIPSP()` now reads the updated NFI download (1,977 plot-measurements with trees, up from 1,754; file names and columns are unchanged). It corrects the dates of some measurements (4 plots), the species of some trees (6 plots) and one tree height; DBH values of trees that were already present are unchanged.

* New `removeImplausibleTreeGrowth()` (drops trees whose DBH shrinks by more than 3 cm or grows by more than 1.5 cm/year between measurements) and `interpolateTreeGaps()` (linearly interpolates DBH where a tree was missed in an intermediate measurement; adds an `interpolated` column). Both are applied in `getPSP()` before tree status is classified.

* `dataPurification_SKPSP()` now removes every measurement of a tree that died of a cause in `codesToExclude`; it stopped with an error before (#24).
* `getPSP(PSPdataTypes = "dummy")` now returns `PSPgis` as an `sf` + `data.table`, as real data does; the plain `sf` made `setkey()` fail in Biomass_speciesParameters.
* `getPSP()` gains `codesToExclude`, damage agent codes to exclude by source (`BC`, `AB`, `SK`, `NFI`) (#24).
* `getPSP(forGMCS = TRUE)` now removes BC trees damaged by mountain pine beetle: it passed the code `"IMB"`, which matches no BC code, instead of `"IBM"` (#24).
