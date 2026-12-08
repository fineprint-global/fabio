# Biofuels -----------------------------------------------------------------

library("data.table")
source("R/00_system_variables.R")
source("R/00_eth_source_functions.R")

path_biofuels <- "input/biofuels/"
dir.create(path_biofuels, recursive = TRUE, showWarnings = FALSE)

# EIA's public bulk download does not require an API key. A local archive can
# be supplied to reproduce a particular data vintage.
archive <- Sys.getenv("FABIO_EIA_INTL_ZIP")
refresh_eia <- !nzchar(archive)
if (refresh_eia) {
  archive <- tempfile(pattern = "eia-intl-", tmpdir = path_biofuels, fileext = ".zip")
  download.file("https://www.eia.gov/opendata/bulk/INTL.zip", archive, mode = "wb")
}
biofuels_eia <- read_eia_ethanol(archive, years)
if (refresh_eia && !file.rename(archive, file.path(path_biofuels, "eia_intl.zip"))) {
  stop("Could not save the validated EIA bulk archive.")
}
saveRDS(biofuels_eia, file.path(path_biofuels, "biofuels_eia.rds"))

# World Energy Statistics is licensed. Provide an SDMX-CSV/TSV file with code
# columns or a CSV download URL accessible with your IEA subscription.
iea_input <- Sys.getenv("FABIO_IEA_ETHANOL_CSV")
legacy_iea <- file.path(path_biofuels, "iea_biofuels_2024.csv")
if (nzchar(iea_input)) {
  biofuels_iea <- read_iea_ethanol(iea_input, years)
} else if (file.exists(legacy_iea)) {
  message("Using the existing IEA biogasoline export in ktoe.")
  biofuels_iea <- fread(legacy_iea, colClasses = "character", skip = 4)
  biofuels_iea <- biofuels_iea[Time %in% as.character(years)]
} else {
  warning("No IEA export configured. Proceeding with EIA ethanol only. ",
          "Set FABIO_IEA_ETHANOL_CSV to include licensed IEA observations.", call. = FALSE)
  biofuels_iea <- data.table(Country = character(), Time = character(), Biogasoline = numeric())
}
saveRDS(biofuels_iea, file.path(path_biofuels, "biofuels_iea.rds"))
