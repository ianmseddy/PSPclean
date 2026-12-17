local_edition(3)

## Three visits for each plot. "fire": burnt at the 2nd visit. "wind": wind removes 80% of basal area at
## the 2nd. "insect": insects remove 80% at the 2nd. "planted": planted stand. "split": two conditions at
## the 2nd visit. "periodic": an old periodic-inventory plot.
fakeFIA <- function() {
  plots <- c("fire", "wind", "insect", "planted", "split", "periodic")
  P <- data.table::CJ(PLOT = seq_along(plots), visit = 1:3)
  P[, `:=`(CN = paste0(PLOT, visit), STATECD = 55L, UNITCD = 1L, COUNTYCD = 1L,
           INVYR = 2000L + 5L * visit, MEASYEAR = 2000L + 5L * visit,
           KINDCD = ifelse(plots[PLOT] == "periodic", 0L, ifelse(visit == 1, 1L, 2L)),
           PLOT_STATUS_CD = 1L, QA_STATUS = 1L, LAT = 45, LON = -90, ELEV = 1000)]
  C <- P[, .(PLT_CN = CN, CONDID = 1L, COND_STATUS_CD = 1L, CONDPROP_UNADJ = 1,
             STDAGE = 40L + 5L * (visit - 1L), STDORGCD = 0L, BALIVE = 100,
             DSTRBCD1 = 0L, DSTRBCD2 = NA_integer_, DSTRBCD3 = NA_integer_,
             TRTCD1 = 0L, TRTCD2 = NA_integer_, TRTCD3 = NA_integer_, name = plots[PLOT], visit)]
  C[name == "fire" & visit == 2, DSTRBCD1 := 31L]
  C[name %in% c("wind", "insect") & visit == 2, BALIVE := 20]
  C[name == "wind" & visit == 2, DSTRBCD1 := 52L]
  C[name == "insect" & visit == 2, DSTRBCD2 := 12L]
  C[name == "planted", STDORGCD := 1L]
  C[name == "split" & visit == 2, CONDPROP_UNADJ := 0.6]
  C <- rbind(C, C[name == "split" & visit == 2][, `:=`(CONDID = 2L, CONDPROP_UNADJ = 0.4)])
  C[, c("name", "visit") := NULL]
  ## per visit: a subplot tree, a sapling (dropped) and a large macroplot tree
  Tr <- P[, .(PLT_CN = rep(CN, 3), SUBP = 1L, TREE = rep(1:3, each = .N), STATUSCD = 1L,
              SPCD = rep(c(316L, 316L, 9999L), each = .N), DIA = rep(c(10, 3, 30), each = .N),
              HT = 50, TPA_UNADJ = rep(c(6.018046, 74.965282, 0.999188), each = .N))]
  list(PLOT = P[, -"visit"], COND = C, TREE = Tr,
       REF_SPECIES = data.table::data.table(SPCD = c(316L, 9999L), GENUS = c("Acer", "Notin"),
                                            SPECIES = c("rubrum", "landr")))
}

test_that("dataPurification_FIAPSP() keeps undisturbed visits and converts units", {
  out <- dataPurification_FIAPSP(fakeFIA())
  pd <- out$plotHeaderData
  visits <- pd[, .N, by = OrigPlotID1]
  ## fire, wind: only the 1st visit; insect: all 3; split: 1st and 3rd; planted and periodic: none
  expect_identical(visits$N, c(1L, 1L, 3L, 2L))
  expect_identical(visits$OrigPlotID1, paste0("FIA_55_1_1_", c(1, 2, 3, 5)))
  expect_true(all(pd$baseSA == 40 & pd$baseYear == 2005))
  expect_equal(unique(pd$PlotSize), 0.0672, tolerance = 1e-3)
  expect_equal(unique(pd$Elevation), 304.8)

  td <- out$treeData
  expect_setequal(td$TreeNumber, c(1001L, 1003L)) # sapling dropped
  expect_equal(unique(td[TreeNumber == 1001, DBH]), 25.4)
  expect_equal(unique(td$Height), 15.24)
  expect_equal(unique(td[TreeNumber == 1001, TreePlotSize]), 0.0672, tolerance = 1e-3)
  expect_equal(unique(td[TreeNumber == 1003, TreePlotSize]), 0.405, tolerance = 1e-3)
  expect_identical(unique(td[TreeNumber == 1003, Species]), "unknown")
  expect_identical(unique(td[TreeNumber == 1001, Species]), "Acer rubrum")
})

test_that("dataPurification_FIAPSP() can keep fires and use another basal area threshold", {
  out <- dataPurification_FIAPSP(fakeFIA(), dstrbCodesToExclude = 80, baLossThreshold = 0.9)
  expect_identical(out$plotHeaderData[, .N, by = OrigPlotID1]$N, c(3L, 3L, 3L, 2L))
})

test_that("interpolateTreeGaps() carries TreePlotSize to filled rows", {
  Trees <- data.table::data.table(OrigPlotID1 = "a", MeasureID = paste0("m", c(1, 2, 3, 2)),
                                  MeasureYear = c(2000, 2005, 2010, 2005), TreeNumber = c(1, 1, 1, 2),
                                  DBH = c(10, 12, 14, 20), TreePlotSize = c(0.4, 0.4, 0.4, 0.4))
  Trees <- Trees[!(TreeNumber == 1 & MeasureYear == 2005)]
  out <- interpolateTreeGaps(Trees)
  expect_identical(out[interpolated == TRUE, TreePlotSize], 0.4)
})
