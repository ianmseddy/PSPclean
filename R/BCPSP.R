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
#' @param trackMPB Logical. If `TRUE`, adds the plot column `baMPB`: the basal area (m2/ha) of trees killed by
#'                 mountain pine beetle (code `IBM`) that are first recorded dead in the measurement.
#'                 0 in the first measurement.
#' @param trackSBW Logical. If `TRUE`, adds the plot column `SBW`: 1 if any tree in the measurement is flagged
#'                 with a spruce budworm code (`IDB`, `IDE`, `IDH`, `IDW`), otherwise 0.
#' @param sppEquiv A table providing species name equivalencies between the original PSP species names
#'                 and the final standardized naming format. Default is `LandR::sppEquivalencies_CA`.
#' @param sppEquivCol Character string. The column in `sppEquiv` that contains the standardized species' names.
#'                    Default is `"Latin_full"`.
#'
#' @return A list containing standardized `plotHeaderData` and `treeData` as `data.table`s.
#'
#' @export
#' @importFrom data.table setnames setkey copy
dataPurification_BCPSP <- function(treeDataRaw, siteHeaderRaw, visitHeaderRaw, plotHeaderRaw,
                                   damageAgentCodes, codesToExclude = "IBM", excludeAllObs = TRUE,
                                   trackMPB = FALSE, trackSBW = FALSE,
                                   sppEquiv = LandR::sppEquivalencies_CA,
                                   sppEquivCol = "Latin_full") {
  treeData <- copy(treeDataRaw)
  siteHeader <- copy(siteHeaderRaw)
  visitHeader <- copy(visitHeaderRaw)
  plotHeader <- copy(plotHeaderRaw)

  # plots need coordinates
  siteHeader <- siteHeader[!is.na(Longitude) & !is.na(Latitude),
                           .(SITE_IDENTIFIER, Longitude, Latitude)]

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

  # filtering damage codes - must remove tree from every measurement. This is done before keeping live
  # trees only, so that a tree recorded as dead of an excluded cause loses its earlier live measurements
  damCols <- paste0("DAM_AGN", c("A", "B", "C", "D", "E"))
  # insect tracking uses main-plot tree records before dead trees are dropped
  insectFlags <- NULL
  if (trackMPB || trackSBW) {
    hasAgent <- function(codes) Reduce(`|`, lapply(damCols, function(x) treeData[[x]] %in% codes))
    mainPlot <- (abs(treeData$PHF_TREE / treeData$BLOWUP_MAIN - 1) < 0.001) %in% TRUE
    treeKey <- paste(treeData$SITE_IDENTIFIER, treeData$PLOT, treeData$TREE_NO)[mainPlot]
    isDead <- treeData$LV_D[mainPlot] == "D"
    mpbBA <- if (trackMPB) {
      deathBasalArea(treeKey, treeData$VISIT_NUMBER[mainPlot], isDead, treeData$DBH[mainPlot],
                     hasAgent("IBM")[mainPlot])
    }
    insectFlags <- trackInsectFlags(treeData[mainPlot], by = "CLSTR_ID", mpbBA = mpbBA,
                                    area = plotSize$PlotSize[match(treeData$CLSTR_ID[mainPlot], plotSize$CLSTR_ID)],
                                    isSBW = if (trackSBW) hasAgent(c("IDB", "IDE", "IDH", "IDW"))[mainPlot],
                                    counted = countedTreeRecords(treeKey, treeData$VISIT_NUMBER[mainPlot], isDead))
  }
  if (!is.null(codesToExclude)) {
    damAgents <- damageAgentCodes[`Damage Agent Code` %in% codesToExclude, ]$Definition
    message("removing trees marked as damaged by: ", paste(damAgents, collapse = ", "))
    isBad <- Reduce(`|`, lapply(damCols, function(x) treeData[[x]] %in% codesToExclude))
    treeData[, treeKey := paste(SITE_IDENTIFIER, PLOT, TREE_NO)]
    # only trees that die are removed from every measurement
    badKeys <- intersect(unique(treeData$treeKey[isBad]), unique(treeData$treeKey[treeData$LV_D == "D"]))
  }

  treeData <- treeData[CLSTR_ID %in% visitHeader$CLSTR_ID &
                         abs(PHF_TREE / BLOWUP_MAIN - 1) < 0.001 & LV_D == "L", ]

  if (!is.null(codesToExclude)) {
    message("removing ", length(badKeys), " trees due to damage from BC PSP")
    if (excludeAllObs) {
      treeData <- treeData[!treeKey %in% badKeys]
    } else {
      treeData <- treeData[!Reduce(`|`, lapply(damCols, function(x) treeData[[x]] %in% codesToExclude))]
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
  if (!is.null(insectFlags)) {
    headerData <- insectFlags[headerData, on = "CLSTR_ID"]
  }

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
  headerData <- headerData[, .SD, .SDcols = c("MeasureID", "OrigPlotID1", "MeasureYear", "Longitude", "Latitude",
                                              "Elevation", "PlotSize", "baseYear", "baseSA", "minDBH",
                                              setdiff(names(insectFlags), "CLSTR_ID"))]

  headerData[, source := "BC"]
  treeData[, source := "BC"]

  return(list(
    "plotHeaderData" = headerData,
    "treeData" = treeData
  ))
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
