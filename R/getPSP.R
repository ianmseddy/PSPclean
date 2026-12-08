#' return a merged PSP object from a vector of data sources
#'
#' @param PSPdataTypes character vector of PSP data sources - e.g. `c("BC", "SK)"`
#' Use `"all"` to get all available sources, and `"dummy"` for freely available data
#' @param destinationPath destination folder for downloaded objects
#' @param forGMCS if `TRUE`, will pre-filter plots with insect mortality to avoid
#' attributing insect mortality with climate
#' @param sppEquiv species equivalencies table.
#' @param sppEquivCol Character string. The column in `sppEquiv` that contains the standardized
#'  name of each species. The default is `"Latin_full"`. It is recommended not to change this as
#'  there must be a one-to-one or one-to-many (e.g. variants, hybrids) relationship for each
#'  column in sppEquiv that is used internally in the different standardization functions (e.g. AB_forestry)
#' @param codesToExclude named list of damage agent codes, by source (`"BC"`,
#'  `"AB"`, `"SK"`, `"NFI"`): every measurement of a tree recorded with one of
#'  them (for `"SK"`, a tree that died of one of these causes) is removed. A
#'  source not named takes the `forGMCS` default (its insect codes if `TRUE`,
#'  none otherwise).
#' @param tidyPlots if `FALSE`, skip the tree and plot quality-control steps (implausible DBH changes,
#'  tree gap filling, tree status), so no plot is dropped by them. Useful to list every plot, e.g. to
#'  extract climate for plots that later quality-control rules may include or exclude.
#'  Default `TRUE`.
#' @param previousBCLocations optional BC plot locations from an earlier run (the `current` table in its
#'  `BCplotLocations` element, or the path to a csv of it), to find the plots that were added, moved or
#'  removed since then. See [trackPlotLocations()].
#' @return a list of standardized plot and tree data.tables. When BC is included, it also has
#'  `BCplotLocations`: the BC plot locations (`current`) and, if `previousBCLocations` was given,
#'  the plots whose location changed (`changes`), for which climate must be retrieved again.
#'
#' @export
#' @importFrom data.table as.data.table
#' @importFrom data.table rbindlist
#' @importFrom reproducible prepInputs
getPSP <- function(PSPdataTypes, destinationPath, forGMCS = FALSE,
                   sppEquiv = LandR::sppEquivalencies_CA,
                   sppEquivCol = "Latin_full", codesToExclude = NULL, tidyPlots = TRUE,
                   previousBCLocations = NULL) {
  if (!is.null(codesToExclude)) {
    unknown <- setdiff(names(codesToExclude), c("BC", "AB", "SK", "NFI"))
    if (!is.list(codesToExclude) || is.null(names(codesToExclude)) || length(unknown)) {
      stop("codesToExclude must be a list named by source, of BC, AB, SK and NFI",
           if (length(unknown)) paste0(" (not ", paste(unknown, collapse = ", "), ")"))
    }
  }
  BCplotLocations <- NULL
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
    if (!any(c("BC", "AB", "SK", "NFI", "ON", "QC", "NB", "all") %in% PSPdataTypes)) {
      stop("Please review dataTypes - incorrect value specified")
    }

    PSPmeasures <- list()
    PSPplots <- list()

    if (any(c("BC", "all") %in% PSPdataTypes)) {
      BCexclude <- damageCodesToExclude("BC", codesToExclude, forGMCS)
      PSPbc <- prepInputsBCPSP(dPath = destinationPath)
      PSPbc <- dataPurification_BCPSP(treeDataRaw = PSPbc$treeDataRaw,
                                      siteHeaderRaw = PSPbc$siteHeaderRaw,
                                      visitHeaderRaw = PSPbc$visitHeaderRaw,
                                      plotHeaderRaw = PSPbc$plotHeaderRaw,
                                      damageAgentCodes = PSPbc$pspBCdamageAgentCodes,
                                      codesToExclude = BCexclude,
                                      sppEquiv = sppEquiv,
                                      sppEquivCol = sppEquivCol,
                                      previousLocations = previousBCLocations)
      BCplotLocations <- list(current = PSPbc$plotLocations, changes = PSPbc$locationChanges)

      PSPmeasures[["BC"]] <- PSPbc$treeData
      PSPplots[["BC"]] <- PSPbc$plotHeaderData
    }

    if (any(c("AB", "all") %in% PSPdataTypes)) {
      ABexclude <- damageCodesToExclude("AB", codesToExclude, forGMCS)
      PSPab <- prepInputsAlbertaPSP(dPath = destinationPath)
      PSPab <- dataPurification_ABPSP(treeMeasure = PSPab$pspABtreeMeasure,
                                      plotMeasure = PSPab$pspABplotMeasure,
                                      tree = PSPab$pspABtree,
                                      plot = PSPab$pspABplot,
                                      codesToExclude = ABexclude,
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
                                      codesToExclude = damageCodesToExclude("SK", codesToExclude, forGMCS),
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
                                      sppEquivCol = sppEquivCol)
      PSPmeasures[["NB"]] <- PSPnb$treeData
      PSPplots[["NB"]] <- PSPnb$plotHeaderData
    }

    if ("QC" %in% PSPdataTypes | "all" %in% PSPdataTypes) {
      PSPqc <- prepInputsQCPSP(dPath = destinationPath)
      PSPqc <- dataPurification_QCPSP(PSPqc, sppEquiv = sppEquiv,
                                      sppEquivCol = sppEquivCol)
      PSPmeasures[["QC"]] <- PSPqc$treeData
      PSPplots[["QC"]] <- PSPqc$plotHeaderData
    }

    if ("NFI" %in% PSPdataTypes | "all" %in% PSPdataTypes) {

      NFIexclude <- damageCodesToExclude("NFI", codesToExclude, forGMCS)
      PSPnfi <- prepInputsNFIPSP(dPath = destinationPath)
      PSPnfi <- dataPurification_NFIPSP(PSPnfi, codesToExclude = NFIexclude,
                                        sppEquiv = sppEquiv,
                                        sppEquivCol = sppEquivCol)
      PSPmeasures[["NFI"]] <- PSPnfi$treeData
      PSPplots[["NFI"]] <- PSPnfi$plotHeaderData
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

  out <- list(PSPplot = PSPplot,
              PSPmeasure = PSPmeasure,
              PSPgis = PSPgis)
  if (!is.null(BCplotLocations)) {
    out$BCplotLocations <- BCplotLocations
  }
  return(out)

}

## Damage agent codes to exclude for one PSP source: those given in `codesToExclude`, else, with
## `forGMCS`, the insect codes the climate-sensitive growth models exclude (BC mountain pine beetle,
## AB code 3, NFI bark beetles; none for SK, as before), else none. BC's mountain pine beetle code is "IBM"; "IMB", used here
## before, matches no BC code, so no tree was removed.
damageCodesToExclude <- function(source, codesToExclude = NULL, forGMCS = FALSE) {
  if (!is.null(codesToExclude[[source]])) {
    return(codesToExclude[[source]])
  }
  if (!isTRUE(forGMCS)) {
    return(NULL)
  }
  switch(source, BC = "IBM", AB = 3, NFI = "IB", NULL)
}
