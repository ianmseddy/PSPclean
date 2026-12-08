globalVariables(c(
  "SITE_IDENTIFIER", "Latitude", "CLSTR_ID", "MEAS_YR", "PROJ_AGE_ADJ", "offset", "baseYear", "baseSA",
  "DBH_LIMIT_TAG", "PLOT_AREA_MAIN", "PLOT_ELEVATION", "Elevation", "PLOT", "BLOWUP_MAIN", "PHF_TREE",
  "LV_D", "treeKey", "TREE_NO", "HEIGHT", "DBH", "MeasureID", "MeasureYear", "TreeNumber", "SPECIES",
  "BC_forestry", "PSP", "OrigPlotID1", "distance_m", "status", "Damage Agent Code"
))



#' Standardize and treat the BC PSP data
#'
#' Cleans and standardizes the British Columbia Forest Analysis and Inventory Branch (FAIB)
#' permanent sample plot data, as published at
#' <https://www.for.gov.bc.ca/ftp/HTS/external/!publish/ground_plot_compilations/psp/>.
#' Only plots with coordinates, a plot size and a positive stand age are kept, and only live trees
#' measured in the main plot (not the small-tree subplots). Each plot is a `SITE_IDENTIFIER`,
#' each visit to a plot is a measurement, and trees of multi-plot sites are pooled
#' (`PlotSize` is the summed area of the plots).
#' Stand age is the projected inventory age adjusted to the measurement year (`PROJ_AGE_ADJ`).
#'
#' @param treeDataRaw `faib_tree_detail`, the raw tree measurements.
#' @param siteHeaderRaw `faib_header`, one row per plot, with its coordinates.
#' @param visitHeaderRaw `faib_sample_byvisit`, one row per plot visit.
#' @param plotHeaderRaw `faib_plot_header`, one row per plot and subplot of each visit.
#' @param damageAgentCodes table of damage agent codes, with columns `Damage Agent Code` and `Definition`.
#' @param codesToExclude A character vector of damage agent codes to exclude from measurements.
#' @param excludeAllObs Logical. If `TRUE`, all prior and future observations of a tree with a damage code
#'                       in `codesToExclude` are removed. Default is `TRUE`.
#' @param sppEquiv A table providing species name equivalencies between the original PSP species names
#'                 and the final standardized naming format. Default is `LandR::sppEquivalencies_CA`.
#' @param sppEquivCol Character string. The column in `sppEquiv` that contains the standardized species' names.
#'                    Default is `"Latin_full"`.
#' @param previousLocations optional plot locations from an earlier run (the `plotLocations`
#'  element of its result, or the path to a csv of it). If supplied, see [trackPlotLocations()].
#' @param locationTolerance distance (m) a plot can move before it counts as moved.
#'
#' @return A list with the standardized `plotHeaderData` and `treeData` (`data.table`s),
#'  `plotLocations` (the longitude and latitude of each plot), and `locationChanges`
#'  (`NULL` unless `previousLocations` is supplied).
#'
#' @export
#' @importFrom data.table setnames setkey copy
dataPurification_BCPSP <- function(treeDataRaw, siteHeaderRaw, visitHeaderRaw, plotHeaderRaw,
                                   damageAgentCodes, codesToExclude = "IBM", excludeAllObs = TRUE,
                                   sppEquiv = LandR::sppEquivalencies_CA,
                                   sppEquivCol = "Latin_full",
                                   previousLocations = NULL, locationTolerance = 1) {
  treeData <- copy(treeDataRaw)
  siteHeader <- copy(siteHeaderRaw)
  visitHeader <- copy(visitHeaderRaw)
  plotHeader <- copy(plotHeaderRaw)

  # plots need coordinates
  siteHeader <- siteHeader[!is.na(Longitude) & !is.na(Latitude),
                           .(SITE_IDENTIFIER, Longitude, Latitude)]
  plotLocations <- siteHeader[, .(OrigPlotID1 = paste0("BCPSP", SITE_IDENTIFIER), Longitude, Latitude)]

  # plots need a stand age. The age is projected to each measurement year,
  # so the offset from the measurement year is constant within a plot
  visitHeader <- visitHeader[SITE_IDENTIFIER %in% siteHeader$SITE_IDENTIFIER & !is.na(MEAS_YR), ]
  visitHeader[, offset := median(PROJ_AGE_ADJ - MEAS_YR, na.rm = TRUE), by = SITE_IDENTIFIER]
  visitHeader <- visitHeader[!is.na(offset), ]
  visitHeader[, baseYear := min(MEAS_YR), by = SITE_IDENTIFIER]
  visitHeader[, baseSA := as.integer(round(offset + baseYear))]
  # a negative age means the inventory age is of a stand that regrew after the plot was measured
  visitHeader <- visitHeader[baseSA > 0, ]
  visitHeader <- visitHeader[, .(CLSTR_ID, SITE_IDENTIFIER, MeasureYear = MEAS_YR, baseYear, baseSA,
                                 minDBH = DBH_LIMIT_TAG)]

  # plots need a plot size; sites with several plots pool their trees
  plotSize <- plotHeader[!is.na(PLOT_AREA_MAIN),
                         .(PlotSize = sum(PLOT_AREA_MAIN)), by = CLSTR_ID]
  visitHeader <- plotSize[visitHeader, on = "CLSTR_ID", nomatch = 0]

  # elevation is the plot average, if recorded
  elevation <- plotHeader[, .(Elevation = mean(PLOT_ELEVATION, na.rm = TRUE)), by = SITE_IDENTIFIER]
  elevation[is.nan(Elevation), Elevation := NA_real_]
  visitHeader <- elevation[visitHeader, on = "SITE_IDENTIFIER"]

  # trees: main plot only. Trees of the small-tree subplots have a larger per-hectare expansion factor
  treeData <- plotHeader[, .(CLSTR_ID, PLOT, BLOWUP_MAIN)][treeData, on = c("CLSTR_ID", "PLOT")]
  treeData <- treeData[CLSTR_ID %in% visitHeader$CLSTR_ID &
                         abs(PHF_TREE / BLOWUP_MAIN - 1) < 0.001 & LV_D == "L", ]

  # filtering damage codes - must remove tree from every measurement
  if (!is.null(codesToExclude)) {
    damAgents <- damageAgentCodes[`Damage Agent Code` %in% codesToExclude, ]$Definition
    message(paste("removing trees marked as damaged by: "), paste(damAgents, collapse = ", "))
    treeData[, treeKey := paste(SITE_IDENTIFIER, PLOT, TREE_NO)]
    damCols <- paste0("DAM_AGN", c("A", "B", "C", "D", "E"))
    isBad <- Reduce(`|`, lapply(damCols, function(x) treeData[[x]] %in% codesToExclude))

    message(paste("removing", sum(isBad), "trees due to damage from BC PSP"))
    if (excludeAllObs) {
      treeData <- treeData[!treeKey %in% treeData$treeKey[isBad]]
    } else {
      treeData <- treeData[!isBad]
    }
    treeData[, treeKey := NULL]
  }

  treeData[, TreeNumber := as.numeric(as.factor(paste(SITE_IDENTIFIER, PLOT, TREE_NO)))]
  treeData[HEIGHT <= 0, HEIGHT := NA]
  treeData <- treeData[!is.na(DBH) & DBH > 0]

  measureIDs <- unique(treeData[, .(CLSTR_ID)])
  measureIDs[, MeasureID := paste0("BCPSP_", .I)]
  treeData <- measureIDs[treeData, on = "CLSTR_ID"]
  treeData[, MeasureYear := visitHeader$MeasureYear[match(CLSTR_ID, visitHeader$CLSTR_ID)]]
  headerData <- measureIDs[visitHeader, on = "CLSTR_ID", nomatch = 0]
  headerData <- siteHeader[headerData, on = "SITE_IDENTIFIER", nomatch = 0]

  # Standardize species
  sppEquiv <- sppEquiv[BC_forestry != "", .SD, .SDcols = c("BC_forestry", sppEquivCol)]
  sppEquiv <- unique(sppEquiv)
  sppEquiv[, BC_forestry := toupper(BC_forestry)]

  treeData <- sppEquiv[treeData, on = .(BC_forestry = SPECIES)]
  setnames(treeData, old = c("BC_forestry", sppEquivCol), new = c("PSP", "Species"))
  treeData[is.na(Species) | Species == "", Species := "unknown"]
  treeData[is.na(PSP) | PSP == "", PSP := "unknown"]

  treeData[, OrigPlotID1 := paste0("BCPSP", SITE_IDENTIFIER)]
  headerData[, OrigPlotID1 := paste0("BCPSP", SITE_IDENTIFIER)]

  treeData <- treeData[, .(MeasureID, OrigPlotID1, MeasureYear, TreeNumber, PSP, Species,
                           DBH, Height = HEIGHT)]
  headerData <- headerData[, .(MeasureID, OrigPlotID1, MeasureYear, Longitude, Latitude,
                               Elevation, PlotSize, baseYear, baseSA, minDBH)]

  headerData[, source := "BC"]
  treeData[, source := "BC"]

  plotLocations <- plotLocations[OrigPlotID1 %in% headerData$OrigPlotID1]
  locationChanges <- if (is.null(previousLocations)) {
    NULL
  } else {
    trackPlotLocations(plotLocations, previousLocations, tolerance = locationTolerance)
  }

  return(list(
    "plotHeaderData" = headerData,
    "treeData" = treeData,
    "plotLocations" = plotLocations,
    "locationChanges" = locationChanges
  ))
}

#' Track changes in plot locations between two runs
#'
#' Climate data are retrieved for each plot location, so plots that were added or moved
#' (for example, when the source publishes corrected coordinates) need their climate retrieved again.
#' This compares the plot locations to those of an earlier run.
#'
#' @param current a `data.table` with columns `OrigPlotID1`, `Longitude` and `Latitude`.
#' @param previous the same kind of table from an earlier run, or the path to a csv of it.
#' @param tolerance distance (m) a plot can move before it counts as moved. Default 1.
#'
#' @return a `data.table` with one row per plot that changed: `OrigPlotID1`, `status`
#'  (`"new"`, `"moved"` or `"removed"`) and, for moved plots, `distance_m`. It has no rows if nothing changed.
#'
#' @export
#' @importFrom data.table fread as.data.table
trackPlotLocations <- function(current, previous, tolerance = 1) {
  if (is.character(previous)) {
    previous <- fread(previous)
  }
  current <- as.data.table(current)[, .(OrigPlotID1, Longitude, Latitude)]
  previous <- as.data.table(previous)[, .(OrigPlotID1, Longitude, Latitude)]

  both <- merge(current, previous, by = "OrigPlotID1", suffixes = c("", ".old"))
  # haversine distance, with a mean earth radius of 6371008.8 m
  rad <- pi / 180
  a <- sin((both$Latitude - both$Latitude.old) * rad / 2)^2 +
    cos(both$Latitude * rad) * cos(both$Latitude.old * rad) *
    sin((both$Longitude - both$Longitude.old) * rad / 2)^2
  both[, distance_m := 2 * 6371008.8 * asin(pmin(1, sqrt(a)))]

  changes <- rbind(
    both[distance_m > tolerance, .(OrigPlotID1, status = "moved", distance_m)],
    current[!OrigPlotID1 %in% previous$OrigPlotID1, .(OrigPlotID1, status = "new", distance_m = NA_real_)],
    previous[!OrigPlotID1 %in% current$OrigPlotID1, .(OrigPlotID1, status = "removed", distance_m = NA_real_)]
  )
  message(sum(changes$status == "moved"), " plots moved, ", sum(changes$status == "new"), " are new and ",
          sum(changes$status == "removed"), " were removed; climate needs to be retrieved again for the moved and new plots.")
  return(changes)
}

#' Source the BC PSP data
#'
#' Downloads the FAIB permanent sample plot compilation from the BC government FTP site.
#' The tree table is large (about 740 MB) and takes a while to download the first time.
#'
#' @param dPath passed to `destinationPath` in `prepInputs()`
#'
#' @return a list of raw BC PSP objects, to pass to [dataPurification_BCPSP()]
#'
#' @export
#' @importFrom reproducible prepInputs
prepInputsBCPSP <- function(dPath) {
  baseUrl <- "https://www.for.gov.bc.ca/ftp/HTS/external/!publish/ground_plot_compilations/psp/"
  getFAIB <- function(file, ...) {
    prepInputs(
      targetFile = file,
      url = paste0(baseUrl, file),
      destinationPath = dPath,
      fun = "data.table::fread",
      ...
    )
  }

  pspBCtree <- getFAIB("faib_tree_detail.csv",
                       select = c("SITE_IDENTIFIER", "CLSTR_ID", "PLOT", "TREE_NO", "SPECIES", "DBH",
                                  "HEIGHT", "LV_D", "PHF_TREE", paste0("DAM_AGN", c("A", "B", "C", "D", "E"))))
  pspBCsite <- getFAIB("faib_header.csv")
  pspBCvisit <- getFAIB("faib_sample_byvisit.csv")
  pspBCplot <- getFAIB("faib_plot_header.csv")

  pspBCdamageAgentCodes <- prepInputs(
    url = "https://drive.google.com/file/d/1pBX5txiKFul3CyZ805seQ9-WNx624Mg4/",
    targetFile = "BCForestry_DamageAgentCodes.csv",
    archive = "BCForestry_DamageAgentCodes.zip",
    destinationPath = dPath,
    fun = "data.table::fread"
  )

  return(list(
    "treeDataRaw" = pspBCtree,
    "siteHeaderRaw" = pspBCsite,
    "visitHeaderRaw" = pspBCvisit,
    "plotHeaderRaw" = pspBCplot,
    "pspBCdamageAgentCodes" = pspBCdamageAgentCodes
  ))
}
