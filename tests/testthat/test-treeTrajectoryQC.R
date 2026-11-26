test_that("removeImplausibleTreeGrowth drops only trees with implausible changes", {
  trees <- data.table::data.table(
    OrigPlotID1 = "p", MeasureID = rep(c("m1", "m2", "m3"), 3), MeasureYear = rep(c(2000, 2010, 2020), 3),
    TreeNumber = rep(1:3, each = 3),
    DBH = c(10, 12, 14,    #plausible
            10, 30, 32,    #2 cm/year
            10, 18, 12)    #shrinks 6 cm
  )
  out <- removeImplausibleTreeGrowth(trees)
  expect_equal(sort(unique(out$TreeNumber)), 1L)
  expect_equal(nrow(out), 3L)
})

test_that("interpolateTreeGaps fills only intermediate measurements the tree was missed in", {
  trees <- data.table::data.table(
    OrigPlotID1 = "p", MeasureID = c("m1", "m2", "m3", "m4", "m1", "m2", "m3", "m4"),
    MeasureYear = c(2000, 2010, 2020, 2030, 2000, 2010, 2020, 2030),
    TreeNumber = rep(1:2, each = 4), PSP = "PICE", Species = "Picea", source = "QC",
    DBH = c(10, 12, 14, 16, 20, NA, NA, NA)
  )[!(TreeNumber == 1 & MeasureYear %in% c(2010, 2020)) & !is.na(DBH)]
  trees <- rbind(trees, data.table::data.table(OrigPlotID1 = "p", MeasureID = c("m2", "m3"),
                                               MeasureYear = c(2010, 2020), TreeNumber = 3L, PSP = "PICE",
                                               Species = "Picea", source = "QC", DBH = c(5, 6)))
  out <- interpolateTreeGaps(trees)
  filled <- out[interpolated == TRUE]
  expect_equal(filled$TreeNumber, c(1L, 1L))
  expect_equal(filled$MeasureYear, c(2010, 2020))
  expect_equal(filled$DBH, c(12, 14))
  expect_equal(filled$MeasureID, c("m2", "m3"))
  expect_equal(nrow(out[TreeNumber == 2]), 1L) #tree 2 has no later measurement: nothing to fill
  expect_equal(nrow(out[TreeNumber == 3]), 2L)
})
