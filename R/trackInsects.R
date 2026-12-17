globalVariables(c("baMPB", "SBW", "obsKey", "obsOrder", "obsDead", "obsRow", "obsCounted", "obsDbh",
                  "obsFlag", "obsBA", "obsArea", "mpbBA"))

## Which tree records count towards the plot-level insect tracking. A living record always counts. A tree
## that dies counts once, at the first record that shows it dead, and only if it was recorded alive earlier;
## later dead records, and trees first recorded dead, do not count.
## `key` identifies the tree, `ord` the order of its measurements, `dead` is TRUE for dead records.
#' @importFrom data.table data.table setorderv nafill fifelse
#' @noRd
countedTreeRecords <- function(key, ord, dead) {
  recs <- data.table(obsKey = key, obsOrder = ord, obsDead = dead %in% TRUE, obsRow = seq_along(key))
  setorderv(recs, c("obsKey", "obsOrder"))
  recs[, obsCounted := !obsDead | (cumsum(obsDead) == 1L & cumsum(!obsDead) > 0L), by = obsKey]
  setorderv(recs, "obsRow")
  recs$obsCounted
}

## Basal area (m2) of each tree, on the record that first shows it dead, if it was recorded alive earlier and
## flagged (`flagged`) at or before that record; 0 on every other record. `dbh` is in cm; a missing DBH
## on the death record is taken from the last measurement that has one.
#' @noRd
deathBasalArea <- function(key, ord, dead, dbh, flagged) {
  recs <- data.table(obsKey = key, obsOrder = ord, obsDead = dead %in% TRUE, obsDbh = dbh,
                     obsFlag = as.integer(flagged %in% TRUE), obsRow = seq_along(key))
  setorderv(recs, c("obsKey", "obsOrder"))
  recs[, `:=`(obsDbh = nafill(obsDbh, type = "locf"), obsFlag = cummax(obsFlag),
              obsCounted = cumsum(obsDead) == 1L & obsDead & cumsum(!obsDead) > 0L), by = obsKey]
  recs[, obsBA := fifelse(obsCounted & obsFlag == 1L & !is.na(obsDbh), pi * (obsDbh / 200)^2, 0)]
  setorderv(recs, "obsRow")
  recs$obsBA
}

## Summarise insect tracking for each plot measurement (`by`, a character vector of columns).
## `mpbBA` (m2 per record, see `deathBasalArea()`) and `area` (plot area in ha per record) give `baMPB`, the
## basal area of MPB-killed trees in m2/ha. `isSBW` is a logical vector, one value per row of `trees`, giving
## `SBW` (1 if any tree is flagged, else 0). `counted` (see `countedTreeRecords()`) restricts the trees used for `SBW`.
trackInsectFlags <- function(trees, by, mpbBA = NULL, area = NULL, isSBW = NULL, counted = NULL) {
  out <- NULL
  if (!is.null(mpbBA)) {
    out <- trees[, .SD, .SDcols = by]
    out[, `:=`(mpbBA = mpbBA, obsArea = area)]
    out <- out[, .(baMPB = sum(mpbBA) / mean(obsArea)), by = by]
  }
  if (!is.null(isSBW)) {
    sbw <- trees[, .SD, .SDcols = by]
    sbw[, SBW := as.numeric(isSBW %in% TRUE)]
    if (!is.null(counted)) sbw <- sbw[counted %in% TRUE]
    sbw <- sbw[, .(SBW = as.integer(any(SBW > 0))), by = by]
    out <- if (is.null(out)) sbw else merge(out, sbw, by = by, all = TRUE)
  }
  out
}
