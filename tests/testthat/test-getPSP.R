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
  for (source in c("BC", "AB", "NFI")) {
    expect_identical(trackFor(source, trackMPB = TRUE, trackSBW = TRUE), c(trackMPB = TRUE, trackSBW = TRUE),
                     info = source)
    expect_identical(trackFor(source), c(trackMPB = FALSE, trackSBW = FALSE), info = source)
  }
  expect_identical(trackFor("SK", trackMPB = TRUE, trackSBW = TRUE), c(trackMPB = TRUE))
  expect_identical(trackFor("QC", trackMPB = TRUE, trackSBW = TRUE), c(trackSBW = TRUE))
})

test_that("trackInsectFlags() gives the percentage of trees flagged and whether any tree is", {
  trees <- data.table::data.table(plot = c("a", "a", "a", "a", "b", "b"))
  out <- trackInsectFlags(trees, by = "plot",
                          isMPB = c(TRUE, FALSE, NA, FALSE, FALSE, FALSE),
                          isSBW = c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE))
  expect_identical(out$plot, c("a", "b"))
  expect_equal(out$pctMPB, c(25, 0))
  expect_identical(out$SBW, c(0L, 1L))
  expect_named(trackInsectFlags(trees, by = "plot", isMPB = rep(TRUE, 6)), c("plot", "pctMPB"))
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
