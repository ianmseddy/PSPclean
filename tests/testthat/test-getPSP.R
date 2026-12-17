local_edition(3)

test_that("damageCodesToExclude() gives the caller's codes, else none", {
  expect_null(damageCodesToExclude("BC"))
  expect_null(damageCodesToExclude("NFI"))

  codes <- list(BC = c("IBM", "IBS", "IDE"), NFI = c("IB", "ID"))
  expect_identical(damageCodesToExclude("BC", codes), c("IBM", "IBS", "IDE"))
  expect_identical(damageCodesToExclude("NFI", codes), c("IB", "ID"))
  expect_null(damageCodesToExclude("AB", codes))
})

test_that("getPSP() passes each source its damage codes", {
  capture <- function(..., codesToExclude = NULL) {
    stop(structure(
      list(message = "", call = NULL, codes = codesToExclude),
      class = c("psp_codes", "error", "condition")
    ))
  }
  local_mocked_bindings(
    prepInputsBCPSP = function(...) list(),
    prepInputsAlbertaPSP = function(...) list(),
    prepInputsSaskatchwanPSP = function(...) list(),
    prepInputsNFIPSP = function(...) list(),
    dataPurification_BCPSP = capture,
    dataPurification_ABPSP = capture,
    dataPurification_SKPSP = capture,
    dataPurification_NFIPSP = capture
  )
  codesFor <- function(source, ...) {
    tryCatch(getPSP(source, tempdir(), ...), psp_codes = function(cnd) cnd$codes)
  }

  codes <- list(BC = c("IBM", "IDE"), AB = c(1L, 3L), SK = 3L, NFI = "IB")
  for (source in names(codes)) {
    expect_identical(codesFor(source, codesToExclude = codes), codes[[source]])
  }
  expect_null(codesFor("BC"))
  expect_null(codesFor("AB"))
})

test_that("getPSP() passes trackMPB and trackSBW to the sources that record them", {
  capture <- function(...) {
    args <- list(...)
    stop(structure(
      list(message = "", call = NULL, trackMPB = args$trackMPB, trackSBW = args$trackSBW),
      class = c("psp_track", "error", "condition")
    ))
  }
  local_mocked_bindings(
    prepInputsBCPSP = function(...) list(),
    prepInputsAlbertaPSP = function(...) list(),
    prepInputsSaskatchwanPSP = function(...) list(),
    prepInputsQCPSP = function(...) list(),
    prepInputsNBPSP = function(...) list(),
    dataPurification_NBPSP = capture,
    prepInputsNFIPSP = function(...) list(),
    dataPurification_BCPSP = capture,
    dataPurification_ABPSP = capture,
    dataPurification_SKPSP = capture,
    dataPurification_QCPSP = capture,
    dataPurification_NFIPSP = capture
  )
  trackFor <- function(source, ...) {
    tryCatch(getPSP(source, tempdir(), ...), psp_track = function(cnd) unlist(cnd[c("trackMPB", "trackSBW")]))
  }
  for (source in c("BC", "AB")) {
    expect_identical(trackFor(source, trackMPB = TRUE, trackSBW = TRUE), c(trackMPB = TRUE), info = source)
    expect_identical(trackFor(source), c(trackMPB = FALSE), info = source)
  }
  for (source in c("QC", "NB")) {
    expect_identical(trackFor(source, trackMPB = TRUE, trackSBW = TRUE), c(trackSBW = TRUE), info = source)
  }
  expect_null(trackFor("NFI", trackMPB = TRUE, trackSBW = TRUE))
  expect_null(trackFor("SK", trackMPB = TRUE, trackSBW = TRUE))
})

test_that("countedTreeRecords() counts a dead tree once, and only if it was seen alive", {
  key <- c(rep("a", 4), rep("b", 3), rep("c", 2))
  ord <- c(1:4, 1:3, 1:2)
  dead <- c(FALSE, TRUE, TRUE, TRUE,  # a: alive, dies in 2, still listed dead afterwards
            TRUE, TRUE, TRUE,         # b: dead at its first record
            FALSE, FALSE)             # c: stays alive
  expect_identical(countedTreeRecords(key, ord, dead),
                   c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE))
})

test_that("deathBasalArea() tallies a flagged tree once, at the record that first shows it dead", {
  ## tree a: alive, flagged and dead in 2, still listed dead in 3; tree b: dead at its first record;
  ## tree c: alive, dies in 3 with no DBH, flagged earlier; tree d: dies but never flagged
  key <- c("a", "a", "a", "b", "b", "c", "c", "c", "d", "d")
  ord <- c(1:3, 1:2, 1:3, 1:2)
  dead <- c(FALSE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, TRUE)
  dbh <- c(20, 20, 20, 30, 30, 40, 40, NA, 10, 10)
  flagged <- c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
  ba <- deathBasalArea(key, ord, dead, dbh, flagged)
  expect_equal(ba, c(0, pi * 0.1^2, 0, 0, 0, 0, 0, pi * 0.2^2, 0, 0))
})

test_that("trackInsectFlags() gives MPB basal area per hectare and uses counted records for SBW", {
  trees <- data.table::data.table(plot = c("a", "a", "b", "b"))
  out <- trackInsectFlags(trees, by = "plot", mpbBA = c(0.1, 0.3, 0, 0), area = c(0.1, 0.1, 0.05, 0.05),
                          isSBW = c(TRUE, TRUE, FALSE, TRUE), counted = c(FALSE, FALSE, TRUE, TRUE))
  expect_identical(out$plot, c("a", "b"))
  expect_equal(out$baMPB, c(4, 0))
  expect_identical(out$SBW, c(NA_integer_, 1L))
  expect_named(trackInsectFlags(trees, by = "plot", isSBW = rep(TRUE, 4)), c("plot", "SBW"))
})

test_that("getPSP() rejects codesToExclude it cannot use, before downloading", {
  expect_snapshot(error = TRUE, {
    getPSP("ON", tempdir(), codesToExclude = list(ON = "IB"))
  })
  expect_snapshot(error = TRUE, {
    getPSP("BC", tempdir(), codesToExclude = c(BC = "IBM"))
  })
  expect_snapshot(error = TRUE, {
    getPSP("BC", tempdir(), codesToExclude = list("IBM"))
  })
})

test_that("BC download feeds dataPurification_BCPSP() with trackMPB = TRUE", {
  skip_on_cran()
  skip_if_offline("www.for.gov.bc.ca")
  dPath <- file.path(tempdir(), "bcpsp")
  dir.create(dPath, showWarnings = FALSE)
  raw <- prepInputsBCPSP(dPath)
  expect_true("VISIT_NUMBER" %in% names(raw$treeDataRaw))
  out <- dataPurification_BCPSP(
    treeDataRaw = raw$treeDataRaw, siteHeaderRaw = raw$siteHeaderRaw,
    visitHeaderRaw = raw$visitHeaderRaw, plotHeaderRaw = raw$plotHeaderRaw,
    damageAgentCodes = raw$pspBCdamageAgentCodes, trackMPB = TRUE
  )
  expect_true("baMPB" %in% names(out$plotHeaderData))
})
