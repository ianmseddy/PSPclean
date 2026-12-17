globalVariables(c(
  "BA", "BALIVE", "CN", "COND_STATUS_CD", "CONDPROP_UNADJ", "COUNTYCD", "DIA", "disturbed",
  "excludedCode", "firstBad", "GENUS", "HT", "INVYR", "KINDCD", "LAT", "Latin", "LON", "MEASYEAR",
  "oneForestCond", "otherNatural", "planted", "PLOT", "PLOT_STATUS_CD", "PLT_CN", "prevBA", "QA_STATUS",
  "SPCD", "SPECIES", "STATECD", "STATUSCD", "STDAGE", "STDORGCD", "SUBP", "TPA_UNADJ", "treated",
  "TREE", "TreePlotSize", "UNITCD", "value", "variable", "ELEV",
  "DSTRBCD1", "DSTRBCD2", "DSTRBCD3", "TRTCD1", "TRTCD2", "TRTCD3"
))

#' Download US Forest Inventory and Analysis (FIA) plot data
#'
#' Downloads the FIA plot, condition and tree tables for the requested states from the
#' FIA DataMart (<https://apps.fs.usda.gov/fia/datamart/CSV/>), plus the FIA species
#' reference table, and reads the columns needed by [dataPurification_FIAPSP()].
#' Tree tables are large (hundreds of MB per state).
#'
#' @param dPath folder where files are downloaded.
#' @param states character vector of two-letter US state abbreviations, e.g. `c("WI", "MN")`.
#' @param ... additional arguments passed to `prepInputs`.
#'
#' @return a list of `data.table`s: `PLOT`, `COND`, `TREE` (all states combined) and `REF_SPECIES`.
#'
#' @export
#' @importFrom data.table fread rbindlist
#' @importFrom reproducible prepInputs
prepInputsFIAPSP <- function(dPath, states, ...) {
  cols <- list(
    PLOT = c("CN", "STATECD", "UNITCD", "COUNTYCD", "PLOT", "INVYR", "MEASYEAR", "KINDCD",
             "PLOT_STATUS_CD", "QA_STATUS", "LAT", "LON", "ELEV"),
    COND = c("PLT_CN", "CONDID", "COND_STATUS_CD", "CONDPROP_UNADJ", "STDAGE", "STDORGCD", "BALIVE",
             paste0("DSTRBCD", 1:3), paste0("TRTCD", 1:3)),
    TREE = c("PLT_CN", "SUBP", "TREE", "STATUSCD", "SPCD", "DIA", "HT", "TPA_UNADJ")
  )
  url <- "https://apps.fs.usda.gov/fia/datamart/CSV/"
  getTable <- function(file, archive, select) {
    prepInputs(url = paste0(url, archive), archive = archive, targetFile = file,
               destinationPath = dPath, fun = NA, ...)
    ## CN identifiers are 15+ digit numbers; read as text to avoid precision loss
    fread(file.path(dPath, file), select = select, integer64 = "character",
          colClasses = list(character = intersect(select, c("CN", "PLT_CN"))))
  }
  out <- lapply(names(cols), function(tab) {
    rbindlist(lapply(states, function(st) {
      getTable(paste0(st, "_", tab, ".csv"), paste0(st, "_", tab, ".zip"), cols[[tab]])
    }))
  })
  names(out) <- names(cols)
  out$REF_SPECIES <- getTable("REF_SPECIES.csv", "FIADB_REFERENCE.zip", c("SPCD", "GENUS", "SPECIES"))
  out
}

#' Standardize US Forest Inventory and Analysis (FIA) plot data
#'
#' Uses plots of the FIA annual inventory (1999 onwards in most states), which share one plot
#' layout: four circular subplots of 24 ft (7.32 m) radius, together 0.0672 ha. Older periodic
#' inventories used other layouts and are excluded. Only plots that are a single forested
#' condition (FIA's term for an area of uniform land use and forest type) at a measurement are kept.
#'
#' Plots are removed entirely if they were ever planted, and from their first measurement with
#' any of the following onwards:
#' * a silvicultural treatment (cutting, site preparation, planting or seeding, or other);
#' * a disturbance code in `dstrbCodesToExclude` (by default fire and human-caused damage);
#' * any other natural disturbance, except insects (10 to 12) and disease (20 to 22), if the plot
#'   lost at least `baLossThreshold` of its live basal area since the previous measurement.
#'
#' Live trees with DBH of at least 5 in (12.7 cm) are kept; saplings, which are measured on
#' smaller microplots, are dropped. In some states, mostly in the Pacific Northwest, trees above a
#' "breakpoint" diameter (usually 24 or 30 in) are measured on larger, 1/4-acre macroplots. Each
#' tree's sampled area is therefore given in `TreePlotSize`, and per-hectare values must sum each
#' tree's value divided by its `TreePlotSize`, not by the plot's `PlotSize`.
#'
#' Plot coordinates published by FIA are shifted by up to about 1.6 km to protect landowners.
#' Stand age (`baseSA`) is FIA's estimated stand age (`STDAGE`) at the first kept measurement.
#'
#' @param FIAlist list of `data.table`s as returned by [prepInputsFIAPSP()].
#' @param sppEquiv species equivalencies table. FIA species are matched by Latin name to `sppEquivCol`;
#'   unmatched species are `"unknown"`.
#' @param sppEquivCol column in `sppEquiv` with the Latin names. Default `"Latin_full"`.
#' @param dstrbCodesToExclude FIA disturbance codes (`DSTRBCD`) that always exclude a plot from that
#'   measurement on. Default fire (30), ground fire (31), crown fire (32) and human-caused damage (80).
#' @param baLossThreshold proportion of live basal area that another natural disturbance must remove
#'   for the plot to be excluded, as an indicator of stand-replacing disturbance. Default `0.75`.
#'
#' @return A list of `plotHeaderData` and `treeData` `data.table`s. DBH is in cm, height in m,
#'   elevation in m, `PlotSize` and `TreePlotSize` in ha. `PSP` is the FIA species code (`SPCD`).
#'
#' @export
#' @importFrom data.table copy fifelse melt set setkey setnames setorder shift
dataPurification_FIAPSP <- function(FIAlist,
                                    sppEquiv = LandR::sppEquivalencies_CA,
                                    sppEquivCol = "Latin_full",
                                    dstrbCodesToExclude = c(30, 31, 32, 80),
                                    baLossThreshold = 0.75) {
  acreToHa <- 0.40468564
  subplotArea <- 4 * pi * (24 * 0.3048)^2 / 10000

  P <- copy(FIAlist$PLOT)
  setnames(P, "CN", "PLT_CN")
  P[, OrigPlotID1 := paste("FIA", STATECD, UNITCD, COUNTYCD, PLOT, sep = "_")]
  ## KINDCD 1-3: annual inventory; 0 and 4 are periodic inventories with other plot layouts
  P <- P[KINDCD %in% 1:3 & !is.na(MEASYEAR) & INVYR != 9999 &
           PLOT_STATUS_CD == 1 & (is.na(QA_STATUS) | QA_STATUS == 1)]

  C <- FIAlist$COND[PLT_CN %in% P$PLT_CN]
  dst <- C[, .(PLT_CN, DSTRBCD1, DSTRBCD2, DSTRBCD3, TRTCD1, TRTCD2, TRTCD3)]
  dst <- melt(dst, id.vars = "PLT_CN", variable.factor = FALSE)[!is.na(value) & value > 0]
  dst <- dst[, .(treated = any(grepl("TRT", variable)),
                 excludedCode = any(grepl("DSTRB", variable) & value %in% dstrbCodesToExclude),
                 otherNatural = any(grepl("DSTRB", variable) &
                                      !value %in% c(10:12, 20:22, dstrbCodesToExclude))),
             by = PLT_CN]
  cond <- C[, .(oneForestCond = .N == 1 && COND_STATUS_CD[1] %in% 1 && CONDPROP_UNADJ[1] %in% 1,
                STDAGE = STDAGE[1],
                planted = any(STDORGCD %in% 1),
                BA = sum(BALIVE * CONDPROP_UNADJ * (COND_STATUS_CD %in% 1), na.rm = TRUE)),
            by = PLT_CN]
  P <- dst[cond[P, on = "PLT_CN"], on = "PLT_CN"]
  for (col in c("treated", "excludedCode", "otherNatural", "planted", "oneForestCond")) {
    set(P, which(is.na(P[[col]])), col, FALSE)
  }
  setorder(P, OrigPlotID1, MEASYEAR)
  P[, prevBA := shift(BA), by = OrigPlotID1]
  P[, disturbed := treated | excludedCode |
      (otherNatural & !is.na(prevBA) & prevBA > 0 & BA <= (1 - baLossThreshold) * prevBA)]

  P <- P[!OrigPlotID1 %in% P[planted == TRUE, OrigPlotID1]]
  P[, firstBad := if (any(disturbed)) as.numeric(min(MEASYEAR[disturbed])) else Inf, by = OrigPlotID1]
  P <- P[MEASYEAR < firstBad & oneForestCond == TRUE]

  ## TPA_UNADJ is trees per acre represented by each tree, i.e. 1 / sampled area
  Tr <- FIAlist$TREE[PLT_CN %in% P$PLT_CN & STATUSCD == 1 & DIA >= 5 & !is.na(TPA_UNADJ)]
  Tr[, TreePlotSize := acreToHa / TPA_UNADJ]

  P <- P[PLT_CN %in% Tr$PLT_CN]
  P[, baseYear := min(MEASYEAR), by = OrigPlotID1]
  base <- P[MEASYEAR == baseYear, .(OrigPlotID1, baseSA = STDAGE)]
  P <- base[P, on = "OrigPlotID1"][!is.na(baseSA) & baseSA > 0]

  sp <- FIAlist$REF_SPECIES[, .(SPCD, Latin = paste(GENUS, SPECIES))]
  sp[!Latin %in% sppEquiv[[sppEquivCol]], Latin := NA_character_]
  Tr <- sp[Tr, on = "SPCD"]

  P[, MeasureID := paste0("FIA_", PLT_CN)]
  plotData <- P[, .(OrigPlotID1, MeasureID, MeasureYear = MEASYEAR, Longitude = LON, Latitude = LAT,
                    Elevation = ELEV * 0.3048, PlotSize = subplotArea, baseYear, baseSA,
                    minDBH = 12.7, source = "FIA")]
  Tr <- P[, .(PLT_CN, OrigPlotID1, MeasureID, MeasureYear = MEASYEAR)][Tr, on = "PLT_CN", nomatch = NULL]
  treeData <- Tr[, .(MeasureID, OrigPlotID1, MeasureYear, TreeNumber = SUBP * 1000L + TREE,
                     PSP = as.character(SPCD), Species = fifelse(is.na(Latin), "unknown", Latin),
                     DBH = DIA * 2.54, Height = HT * 0.3048, TreePlotSize, source = "FIA")]
  setkey(plotData, OrigPlotID1, MeasureID, MeasureYear)

  return(list(plotHeaderData = plotData, treeData = treeData))
}
