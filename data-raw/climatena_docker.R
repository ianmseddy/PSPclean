# Stand-alone example script (not part of the package): annual climate for every PSP plot
# location from ClimateNA, run in Linux through Docker (no Windows needed).
#
# Needs:
#  * the `climatena-wine` Docker image (https://github.com/PredictiveEcology/climateData, docker/climatena),
#    built for the same user id as yours (`id -u`);
#  * an unpacked ClimateNA folder (download from https://climatena.ca), set as `cnaDir`.
#
# ClimateNA reads our plot locations as a csv of points (not a gridded DEM), and runs one year at a time.
# Input csv files must have Windows line endings, or ClimateNA silently produces nothing.

library(data.table)
library(PSPclean)

cnaDir <- normalizePath("data-raw/climatena_exe")    # unpacked ClimateNA_v7.70
cnaExe <- "ClimateNA_v7.70.exe"
image <- "climatena-wine"
outDir <- normalizePath("data-raw/climatena_out", mustWork = FALSE)
dPath <- "data-raw/inputs"
years <- 1901:2025        # must exist in ClimateNA's Perioddat folder (Year_<year>.ann)
variables <- "MSY"        # monthly, seasonal and annual variables
nParallel <- 16           # each ClimateNA job is single-threaded
dir.create(outDir, showWarnings = FALSE, recursive = TRUE)

# plot locations: id1, id2, lat, long, elev (elevation from a DEM where the plot has none).
# Delete locations.csv to rebuild it from the current PSPclean data.
locsFile <- file.path(outDir, "locations.csv")
if (!file.exists(locsFile)) {
  PSP <- getPSP(PSPdataTypes = c("BC", "AB", "SK", "ON", "NB", "QC", "NFI"),
                destinationPath = dPath, tidyPlots = FALSE)
  tmp <- tempfile(fileext = ".csv")
  prepPSP_climateNA(dPath = dPath, filename2 = tmp, PSPplot = PSP$PSPplot, PSPgis = PSP$PSPgis)
  locs <- fread(tmp)
  locs <- locs[!is.na(lat) & !is.na(long)]
  locs[is.na(elev), elev := -9999] # ClimateNA then uses its own elevation
  fwrite(locs, locsFile, eol = "\r\n")
}
message(nrow(fread(locsFile)), " plot locations")

runYear <- function(year) {
  outFile <- file.path(outDir, sprintf("Year_%d%s.csv", year, variables))
  if (file.exists(outFile)) return(outFile)
  win <- function(f) paste0("Z:", gsub("/", "\\\\", f)) # container path as a Wine path
  cmd <- sprintf(
    "cd /opt/climatena && xvfb-run -a wine %s /%s /Year_%d.ann '/%s' '/%s' >/dev/null 2>&1; wineserver -w",
    cnaExe, variables, year, win("/data/out/locations.csv"),
    win(sprintf("/data/out/%s", basename(outFile)))
  )
  system2("docker", c("run", "--rm", "--user", paste0(system("id -u", intern = TRUE), ":",
                                                       system("id -g", intern = TRUE)),
                      "--cpus", "1", "--memory", "1g", "--entrypoint", "sh",
                      "-v", shQuote(paste0(cnaDir, ":/opt/climatena:ro")),
                      "-v", shQuote(paste0(outDir, ":/data/out")),
                      image, "-c", shQuote(cmd)))
  outFile
}

files <- parallel::mclapply(years, runYear, mc.cores = nParallel)

# combine years; -9999 is ClimateNA's missing value
climate <- rbindlist(lapply(files, function(f) {
  if (!file.exists(f)) return(NULL)
  d <- fread(f, na.strings = "-9999")
  d[, Year := as.integer(sub("Year_(\\d+).*", "\\1", basename(f)))]
}), use.names = TRUE, fill = TRUE)
setnames(climate, "id1", "OrigPlotID1")
climate[, id2 := NULL]
setcolorder(climate, c("OrigPlotID1", "Year"))
fwrite(climate, "data-raw/PSP_climate_climatena.csv")
message("missing years: ", paste(setdiff(years, unique(climate$Year)), collapse = ", "))

# Drafted with assistance from GitHub Copilot CLI (Claude).
