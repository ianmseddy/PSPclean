# PSPclean (development version)

* `prepInputsNFIPSP()` now reads the updated NFI download (1,977 plot-measurements with trees, up from 1,754; file names and columns are unchanged). It corrects the dates of some measurements (4 plots), the species of some trees (6 plots) and one tree height; DBH values of trees that were already present are unchanged.

* New `removeImplausibleTreeGrowth()` (drops trees whose DBH shrinks by more than 3 cm or grows by more than 1.5 cm/year between measurements) and `interpolateTreeGaps()` (linearly interpolates DBH where a tree was missed in an intermediate measurement; adds an `interpolated` column). Both are applied in `getPSP()` before tree status is classified.

* `dataPurification_SKPSP()` now removes every measurement of a tree that died of a cause in `codesToExclude`; it stopped with an error before (#24).
* `getPSP(PSPdataTypes = "dummy")` now returns `PSPgis` as an `sf` + `data.table`, as real data does; the plain `sf` made `setkey()` fail in Biomass_speciesParameters.
* `getPSP()` gains `codesToExclude`, damage agent codes to exclude by source (`BC`, `AB`, `SK`, `NFI`) (#24).
* `getPSP(forGMCS = TRUE)` now removes BC trees damaged by mountain pine beetle: it passed the code `"IMB"`, which matches no BC code, instead of `"IBM"` (#24).
