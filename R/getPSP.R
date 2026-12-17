#' return a merged PSP object from a vector of data sources
#'
#' @param PSPdataTypes character vector of PSP data sources - e.g. `c("BC", "SK)"`
#' Use `"all"` to get all available sources, and `"dummy"` for freely available data
#' @param destinationPath destination folder for downloaded objects
#' @param trackMPB if `TRUE`, adds the plot column `baMPB` to the plot data: the basal area (m2/ha) of trees
#' killed by mountain pine beetle. A tree is counted once, in the first measurement that records it dead, and
#' only if it was recorded alive in an earlier measurement, so `baMPB` is 0 in a plot's first measurement. Its
#' diameter is the one recorded at death, or at the last measurement that has one. A tree counts if it is
#' flagged at or before its death. Trees are not removed. The
#' flag is the mountain pine beetle code in BC (`IBM`) and AB (cause 3). SK and NFI only record bark beetles
#' in general, so they are not tracked. It is `NA` for the other sources, which do not record it.
#' @param trackSBW if `TRUE`, adds the plot column `SBW` to the plot data: 1 if the plot measurement has
#' spruce budworm, otherwise 0. In NB it is
#' 1 if any tree has a current defoliation class of 3 to 5 (41 to 100%) in `curpct`. In QC it is the
#' plot-level epidemic label (light epidemic `PERTURB` `"EL"` or severe epidemic `ORIGINE` `"ES"`), as QC
#' does not record the affected trees. It is `NA` for the other sources, including BC, AB and NFI, which
#' do not record budworm specifically.
#' @param sppEquiv species equivalencies table.
#' @param sppEquivCol Character string. The column in `sppEquiv` that contains the standardized
#'  name of each species. The default is `"Latin_full"`. It is recommended not to change this as
#'  there must be a one-to-one or one-to-many (e.g. variants, hybrids) relationship for each
#'  column in sppEquiv that is used internally in the different standardization functions (e.g. AB_forestry)
#' @param codesToExclude named list of damage agent codes, by source (`"BC"`,
#'  `"AB"`, `"SK"`, `"SKcondition"`, `"NFI"`, `"QC"`, `"NB"`): every measurement of a tree recorded with one of
#'  them that later dies (for `"SK"`, a tree that died of one of these causes) is removed. A source not
#'  named has no trees removed. Use `trackMPB` and `trackSBW` to keep the trees and record the insects instead.
#' @param tidyPlots if `FALSE`, skip the tree and plot quality-control steps (implausible DBH changes,
#'  tree gap filling, tree status), so no plot is dropped by them. Useful to list every plot, e.g. to
#'  extract climate for plots that later quality-control rules may include or exclude.
#'  Default `TRUE`.
#' @param FIAstates character vector of two-letter US state abbreviations (e.g. `c("WI", "MN")`) whose
#'  Forest Inventory and Analysis (FIA) plots are added when `PSPdataTypes` includes `"FIA"` (or `"all"`;
#'  with `"all"` and no states, FIA is skipped). FIA tree data have a `TreePlotSize` column (ha), the area on
#'  which each tree was sampled; see [dataPurification_FIAPSP()]. It is `NA` for the other sources,
#'  where every tree was sampled on the plot's `PlotSize`.
#' @return a list of standardized plot and tree data.tables
#'
#' @export
#' @importFrom data.table as.data.table
#' @importFrom data.table rbindlist
#' @importFrom reproducible prepInputs
getPSP <- function(PSPdataTypes, destinationPath, trackMPB = FALSE, trackSBW = FALSE,
                   sppEquiv = LandR::sppEquivalencies_CA,
                   sppEquivCol = "Latin_full", codesToExclude = NULL, tidyPlots = TRUE,
                   FIAstates = NULL) {
  if (!is.null(codesToExclude)) {
    unknown <- setdiff(names(codesToExclude), c("BC", "AB", "SK", "SKcondition", "NFI", "QC", "NB"))
    if (!is.list(codesToExclude) || is.null(names(codesToExclude)) || length(unknown)) {
      stop("codesToExclude must be a list named by source, of BC, AB, SK, SKcondition, NFI, QC and NB",
           if (length(unknown)) paste0(" (not ", paste(unknown, collapse = ", "), ")"))
    }
  }
  if ("dummy" %in% PSPdataTypes) {
    message("generating randomized PSP data")

    PSPmeasure <- prepInputs(targetFile = "randomizedPSPmeasure.rds",
                             archive = "randomized_LandR_speciesParameters_Inputs.zip",
                             url =  "https://drive.google.com/file/d/1LmOaEtCZ6EBeIlAm6ttfLqBqQnQu4Ca7/view?usp=sharing",
                             destinationPath = destinationPath,
                             fun = "readRDS")

    PSPplot <- prepInputs(targetFile = "randomizedPSPplot.rds",
                          archive = "randomized_LandR_speciesParameters_Inputs.zip",
                          url = "https://drive.google.com/file/d/1LmOaEtCZ6EBeIlAm6ttfLqBqQnQu4Ca7/view?usp=sharing",
                          destinationPath = destinationPath,
                          fun = "readRDS")

    PSPgis <- prepInputs(targetFile = "randomizedPSPgis.rds",
                         archive = "randomized_LandR_speciesParameters_Inputs.zip",
                         url = "https://drive.google.com/file/d/1LmOaEtCZ6EBeIlAm6ttfLqBqQnQu4Ca7/view?usp=sharing",
                         overwrite = TRUE,
                         destinationPath = destinationPath,
                         fun = "readRDS")
    ## the dummy RDS is a plain sf; real data is sf + data.table (see geoCleanPSP)
    PSPgis <- sf::st_as_sf(data.table::as.data.table(PSPgis))
    PSPmeasure[, source := "simulated"]
    PSPplot[, source := "simulated"]
    temp <- sppEquiv[PSP != "", .SD[1], by = c("PSP")]
    temp <- unique(temp[, .SD, .SDcols = c("PSP", sppEquivCol)])
    PSPmeasure <- temp[PSPmeasure, on = c("PSP" = "newSpeciesName")]
    PSPmeasure[, c("PSP", "OrigPlotID2") := NULL]
    setnames(PSPmeasure, old = c(sppEquivCol, "Species"), new = c("Species", "PSP"))

  } else if (!any(PSPdataTypes %in% "none")) {
    if (!any(c("BC", "AB", "SK", "NFI", "ON", "QC", "NB", "FIA", "all") %in% PSPdataTypes)) {
      stop("Please review dataTypes - incorrect value specified")
    }
    if ("FIA" %in% PSPdataTypes && !length(FIAstates)) {
      stop("PSPdataTypes 'FIA' requires FIAstates, e.g. FIAstates = c('WI', 'MN')")
    }

    PSPmeasures <- list()
    PSPplots <- list()

    if (any(c("BC", "all") %in% PSPdataTypes)) {
      BCexclude <- damageCodesToExclude("BC", codesToExclude)
      PSPbc <- prepInputsBCPSP(dPath = destinationPath)
      PSPbc <- dataPurification_BCPSP(treeDataRaw = PSPbc$treeDataRaw,
                                      siteHeaderRaw = PSPbc$siteHeaderRaw,
                                      visitHeaderRaw = PSPbc$visitHeaderRaw,
                                      plotHeaderRaw = PSPbc$plotHeaderRaw,
                                      damageAgentCodes = PSPbc$pspBCdamageAgentCodes,
                                      codesToExclude = BCexclude,
                                      trackMPB = trackMPB,
                                      sppEquiv = sppEquiv,
                                      sppEquivCol = sppEquivCol)

      PSPmeasures[["BC"]] <- PSPbc$treeData
      PSPplots[["BC"]] <- PSPbc$plotHeaderData
    }

    if (any(c("AB", "all") %in% PSPdataTypes)) {
      ABexclude <- damageCodesToExclude("AB", codesToExclude)
      PSPab <- prepInputsAlbertaPSP(dPath = destinationPath)
      PSPab <- dataPurification_ABPSP(treeMeasure = PSPab$pspABtreeMeasure,
                                      plotMeasure = PSPab$pspABplotMeasure,
                                      tree = PSPab$pspABtree,
                                      plot = PSPab$pspABplot,
                                      codesToExclude = ABexclude,
                                      trackMPB = trackMPB,
                                      sppEquiv = sppEquiv,
                                      sppEquivCol = sppEquivCol)
      ## TODO: confirm if they really didn't record species on 11K trees
      PSPmeasures[["AB"]] <- PSPab$treeData
      PSPplots[["AB"]] <- PSPab$plotHeaderData
    }

    if (any(c("SK", "all") %in% PSPdataTypes)) {
      PSPsk <- prepInputsSaskatchwanPSP(dPath = destinationPath)
      PSPsk <- dataPurification_SKPSP(SADataRaw = PSPsk$SADataRaw,
                                      plotHeaderRaw = PSPsk$plotHeaderRaw,
                                      measureHeaderRaw = PSPsk$measureHeaderRaw,
                                      treeDataRaw = PSPsk$treeDataRaw,
                                      codesToExclude = damageCodesToExclude("SK", codesToExclude),
                                      conditionCodesToExclude = damageCodesToExclude("SKcondition", codesToExclude),
                                      sppEquiv = sppEquiv,
                                      sppEquivCol = sppEquivCol)
      PSPmeasures[["SK"]] <- PSPsk$treeData
      PSPplots[["SK"]] <- PSPsk$plotHeaderData

      # TSPsk <- prepInputsSaskatchwanTSP(dPath = destinationPath)
      # TSPsk <- dataPurification_SKTSP_Mistik(compiledPlotData = TSPsk$compiledPlotData,
      #                                        compiledTreeData = TSPsk$compiledTreeData)
      # PSPmeasures[["SKtsp"]] <- TSPsk$treeData
      # PSPplots[["SKtsp"]] <- TSPsk$plotHeaderData
    }

    if (any(c("ON", "all") %in% PSPdataTypes)) {
      PSPon <- prepInputsOntarioPSP(dPath = destinationPath)
      ## the latin is used to translate species into common names for the biomass equations
      PSPon <- dataPurification_ONPSP(PSPon,
                                      sppEquiv = sppEquiv,
                                      sppEquivCol = sppEquivCol)
      PSPmeasures[["ON"]] <- PSPon$treeData
      PSPplots[["ON"]] <- PSPon$plotHeaderData
    }

    if (any(c("NB", "all") %in% PSPdataTypes)) {
      PSPnb <- prepInputsNBPSP(dPath = destinationPath)
      ## the latin is used to translate species into common names for the biomass equations
      PSPnb <- dataPurification_NBPSP(PSPnb, sppEquiv = sppEquiv,
                                      sppEquivCol = sppEquivCol,
                                      codesToExclude = damageCodesToExclude("NB", codesToExclude),
                                      trackSBW = trackSBW)
      PSPmeasures[["NB"]] <- PSPnb$treeData
      PSPplots[["NB"]] <- PSPnb$plotHeaderData
    }

    if ("QC" %in% PSPdataTypes | "all" %in% PSPdataTypes) {
      PSPqc <- prepInputsQCPSP(dPath = destinationPath)
      PSPqc <- dataPurification_QCPSP(PSPqc, sppEquiv = sppEquiv,
                                      sppEquivCol = sppEquivCol,
                                      codesToExclude = damageCodesToExclude("QC", codesToExclude),
                                      trackSBW = trackSBW)
      PSPmeasures[["QC"]] <- PSPqc$treeData
      PSPplots[["QC"]] <- PSPqc$plotHeaderData
    }

    if ("NFI" %in% PSPdataTypes | "all" %in% PSPdataTypes) {

      NFIexclude <- damageCodesToExclude("NFI", codesToExclude)
      PSPnfi <- prepInputsNFIPSP(dPath = destinationPath)
      PSPnfi <- dataPurification_NFIPSP(PSPnfi, codesToExclude = NFIexclude,
                                        sppEquiv = sppEquiv,
                                        sppEquivCol = sppEquivCol)
      PSPmeasures[["NFI"]] <- PSPnfi$treeData
      PSPplots[["NFI"]] <- PSPnfi$plotHeaderData
    }

    if (any(c("FIA", "all") %in% PSPdataTypes) && length(FIAstates)) {
      PSPfia <- prepInputsFIAPSP(dPath = destinationPath, states = FIAstates)
      PSPfia <- dataPurification_FIAPSP(PSPfia, sppEquiv = sppEquiv, sppEquivCol = sppEquivCol)
      PSPmeasures[["FIA"]] <- PSPfia$treeData
      PSPplots[["FIA"]] <- PSPfia$plotHeaderData
    }

    PSPmeasure <- rbindlist(PSPmeasures, fill = TRUE)
    PSPplot <- rbindlist(PSPplots, fill = TRUE)

    #Parvin's cleaning functions here:
    #first one : Identifies statistical outliers in key variables (e.g., DBH)
    # this is too slow in practice for the few measurements that are identified
    # We choose to address these records upstream
    # cleaningData1 <- detect_dbh_outliers(Trees = PSPmeasure)
    # PSPmeasure <- cleaningData1$Trees
    # #View outliers
    # outliers <- PSPmeasure[is_outlier_z == TRUE]
    # PSPplot <- PSPplot[OrigPlotID1 %in% cleaningData1$OrigPlotID1s,]

    #remove duplicates
    PSPmeasure <- PSPmeasure[!duplicated(PSPmeasure)]

    #second one : Identify and resolves all inconsistencies, when a tree number in a Plot is linked to multiple Species Names
    PSPmeasure <- treenum_to_multiplePSP(Trees = PSPmeasure)

    if (tidyPlots) {
      #third one : Process Implausible DBH Changes Across Measurement Years
      cleaningData3 <- process_dbh_issues(Trees = PSPmeasure)
      PSPmeasure <- cleaningData3$Trees
      PSPplot <- PSPplot[OrigPlotID1 %in% cleaningData3$OrigPlotID1s,]

      #tree-level: drop trees with implausible DBH changes, then fill trees missed in an intermediate measurement
      PSPmeasure <- removeImplausibleTreeGrowth(PSPmeasure)
      PSPmeasure <- interpolateTreeGaps(PSPmeasure)

      #fourth one : Classify Tree Status Based on Measurement History (e.g., Regeneration, Last Measurement, Alive),
      cleaningData4 <- classify_tree_status(Trees = PSPmeasure)
      PSPmeasure <- cleaningData4$Trees
      PSPplot <- PSPplot[OrigPlotID1 %in%cleaningData4$OrigPlotID1s,]
    }

    #whatever is corrected needs to be called PSPPlot, PSPmeasure still

    #fix GIS GIS
    PSPgis <- geoCleanPSP(Locations = PSPplot)

    ## clean up
    toRemove <- c("Zone", "Datum", "Easting", "Northing", "Latitude", "Longitude")
    toRemove <- toRemove[toRemove %in% colnames(PSPplot)]
    set(PSPplot, NULL, toRemove, NULL)

    #keep only plots with valid coordinates
    # PSPmeasure <- PSPmeasure[OrigPlotID1 %in% PSPgis$OrigPlotID1,]
    # PSPplot <- PSPplot[OrigPlotID1 %in% PSPgis$OrigPlotID1,]
    PSPmeasure <- PSPmeasure[PSPmeasure$OrigPlotID1 %in% PSPgis$OrigPlotID1, ]
    PSPplot <- PSPplot[PSPplot$OrigPlotID1 %in% PSPgis$OrigPlotID1, ]

  }

  #safety catch in case for some reason a user has supplied their own outdated sppEquiv
  #library(data.table)
  setDT(PSPmeasure)
  PSPmeasure[is.na(Species), Species := ""] #the convention

  return(list(PSPplot = PSPplot,
              PSPmeasure = PSPmeasure,
              PSPgis = PSPgis))

}

## Damage agent codes to exclude for one PSP source: those given in `codesToExclude`, else none.
damageCodesToExclude <- function(source, codesToExclude = NULL) {
  codesToExclude[[source]]
}
