globalVariables(c("pctMPB", "SBW"))

## Summarise insect flags of the trees in each plot measurement (`by`, a character vector of columns).
## `isMPB` and `isSBW` are logical vectors, one value per row of `trees`, or NULL to skip them.
## Returns `pctMPB` (percentage of trees flagged, 0-100) and/or `SBW` (1 if any tree is flagged, else 0).
trackInsectFlags <- function(trees, by, isMPB = NULL, isSBW = NULL) {
  flags <- trees[, .SD, .SDcols = by]
  if (!is.null(isMPB)) flags[, pctMPB := as.numeric(isMPB %in% TRUE)]
  if (!is.null(isSBW)) flags[, SBW := as.numeric(isSBW %in% TRUE)]
  vals <- setdiff(names(flags), by)
  flags <- flags[, lapply(.SD, mean), by = by, .SDcols = vals]
  if ("pctMPB" %in% vals) flags[, pctMPB := 100 * pctMPB]
  if ("SBW" %in% vals) flags[, SBW := as.integer(SBW > 0)]
  flags
}
