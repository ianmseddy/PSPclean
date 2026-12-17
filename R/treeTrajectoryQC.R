globalVariables(c(
  "DBH", "MeasureYear", "MeasureID", "OrigPlotID1", "TreeNumber", "diff_dbh",
  "implausible", "interpolated", "prevDBH", "prevYear", "nextDBH", "nextYear",
  "dbhNext", "yearNext", "yearPrev", "dbhPrev", "i.MeasureID", "i.MeasureYear"
))

#' Remove trees with implausible DBH changes
#'
#' Removes every measurement of any tree whose DBH shrinks by more than `maxShrink` cm or grows by more
#' than `maxGrowthRate` cm per year between two consecutive measurements. A change this large is nearly
#' always a typo or a tree number reused for another stem, so the trajectory cannot be trusted
#' and is dropped entirely, rather than guessing which measurement is wrong.
#' This is a tree-level complement to [process_dbh_issues()], which only removes whole plots.
#'
#' @param Trees a `data.table` of tree measurements with `OrigPlotID1`, `TreeNumber`, `MeasureYear` and `DBH`.
#' @param maxShrink the largest tolerated decrease in DBH between consecutive measurements (cm).
#' @param maxGrowthRate the largest tolerated DBH increase per year between consecutive measurements (cm/year).
#'
#' @return `Trees` without the implausible trees.
#'
#' @export
#' @importFrom data.table as.data.table copy setorder shift
removeImplausibleTreeGrowth <- function(Trees, maxShrink = 3, maxGrowthRate = 1.5) {
  Trees <- copy(as.data.table(Trees))
  setorder(Trees, OrigPlotID1, TreeNumber, MeasureYear)
  Trees[, implausible := {
    dd <- DBH - shift(DBH)
    dy <- MeasureYear - shift(MeasureYear)
    any(dd < -maxShrink | dd / dy > maxGrowthRate, na.rm = TRUE)
  }, by = .(OrigPlotID1, TreeNumber)]
  Trees <- Trees[implausible == FALSE]
  Trees[, implausible := NULL]
  return(Trees)
}

#' Interpolate DBH for trees missing from an intermediate measurement
#'
#' A tree that is measured before and after a plot measurement, but is absent from it, is assumed
#' to have been missed. Its DBH in the missing measurement is linearly interpolated by year.
#' Only measurements of the plot that other trees were recorded in are filled, and only between a tree's
#' first and last measurement. Interpolated rows have `interpolated = TRUE` and no `Height`.
#' `diff_dbh` is recalculated.
#'
#' @param Trees a `data.table` of tree measurements with `MeasureID`, `OrigPlotID1`, `MeasureYear`,
#'  `TreeNumber` and `DBH`.
#'
#' @return `Trees` with added rows and an `interpolated` column.
#'
#' @export
#' @importFrom data.table as.data.table copy setorder shift rbindlist
interpolateTreeGaps <- function(Trees) {
  Trees <- copy(as.data.table(Trees))
  Trees[, interpolated := FALSE]
  events <- unique(Trees[, .(OrigPlotID1, MeasureID, MeasureYear)])

  span <- Trees[, .(firstYear = min(MeasureYear), lastYear = max(MeasureYear)),
                by = .(OrigPlotID1, TreeNumber)]
  expected <- span[events, on = .(OrigPlotID1, firstYear < MeasureYear, lastYear > MeasureYear),
                   .(OrigPlotID1, TreeNumber, MeasureID = i.MeasureID, MeasureYear = i.MeasureYear),
                   nomatch = NULL]
  missed <- expected[!Trees, on = .(OrigPlotID1, TreeNumber, MeasureYear)]

  if (nrow(missed)) {
    known <- Trees[, .(OrigPlotID1, TreeNumber, MeasureYear, DBH)]
    setorder(known, OrigPlotID1, TreeNumber, MeasureYear)
    before <- known[, .(OrigPlotID1, TreeNumber, yearPrev = MeasureYear, dbhPrev = DBH)]
    after <- known[, .(OrigPlotID1, TreeNumber, yearNext = MeasureYear, dbhNext = DBH)]
    missed <- before[missed, on = .(OrigPlotID1, TreeNumber, yearPrev < MeasureYear), mult = "last",
                     .(OrigPlotID1, TreeNumber, MeasureID, MeasureYear = i.MeasureYear, yearPrev = x.yearPrev, dbhPrev)]
    missed <- after[missed, on = .(OrigPlotID1, TreeNumber, yearNext > MeasureYear), mult = "first",
                    .(OrigPlotID1, TreeNumber, MeasureID, MeasureYear = i.MeasureYear, yearPrev, dbhPrev,
                      yearNext = x.yearNext, dbhNext)]
    missed[, DBH := dbhPrev + (dbhNext - dbhPrev) * (MeasureYear - yearPrev) / (yearNext - yearPrev)]
    constant <- unique(Trees[, .SD, .SDcols = intersect(c("OrigPlotID1", "TreeNumber", "PSP", "Species", "source", "TreePlotSize"),
                                                         names(Trees))])
    missed <- constant[missed[, .(OrigPlotID1, TreeNumber, MeasureID, MeasureYear, DBH)],
                       on = .(OrigPlotID1, TreeNumber), mult = "first"]
    missed[, interpolated := TRUE]
    Trees <- rbindlist(list(Trees, missed), fill = TRUE)
  }

  setorder(Trees, OrigPlotID1, TreeNumber, MeasureYear)
  Trees[, diff_dbh := DBH - shift(DBH), by = .(OrigPlotID1, TreeNumber)]
  return(Trees)
}
