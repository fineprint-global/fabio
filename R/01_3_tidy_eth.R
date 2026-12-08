
library("data.table")
source("R/01_tidy_functions.R")

regions <- fread("inst/regions_full.csv")


# EIA Bio-Ethanol ---------------------------------------------------------

cat("\nTidying EIA biofuels.\n")

eth_eia <- readRDS("input/biofuels/biofuels_eia.rds")

# Country concordance
country_match <- match(eth_eia[["iso3c"]], regions[["iso3c"]])
eth_eia[, `:=`(area = regions$name[country_match],
  area_code = regions$code[country_match], area_name = NULL)]

eth_eia <- dt_filter(eth_eia, !is.na(area))

eth_eia <- melt(eth_eia, id.vars = c("iso3c", "area", "area_code", "item"),
  variable.name = "year", value.name = "value_eia", variable.factor = FALSE)

eth_eia[, value_eia := as.numeric(value_eia)]
eth_eia <- dt_filter(eth_eia, !is.na(value_eia))

eth_eia <- area_merge(eth_eia, orig = 62, dest = 238, pattern = "Ethiopia")

# Convert EIA's thousand metric tons to tonnes.
eth_eia[, `:=`(value_eia = round(value_eia * 1000), unit = "tonnes")]

rm(country_match)


# IEA Bio-Ethanol ---------------------------------------------------------

cat("\nTidying IEA ethanol.\n")

eth_iea <- readRDS("input/biofuels/biofuels_iea.rds")

# SDMX provides ISO3 and mass in kilotonnes. Older IEA exports used country
# names and energy units, so retain the legacy conversion for those inputs.
if ("iso3c" %in% names(eth_iea)) {
  country_match <- match(eth_iea$iso3c, regions$iso3c)
} else {
  country_match <- match(eth_iea$Country, regions$iea)
}
if (!"source_unit" %in% names(eth_iea)) eth_iea[, source_unit := "ktoe"]
eth_iea[, `:=`(area = regions$name[country_match], area_code = regions$code[country_match],
               year = as.character(Time), value_iea = as.numeric(Biogasoline), unit = "tonnes")]
eth_iea <- eth_iea[!is.na(area) & !is.na(value_iea),
                   .(area, area_code, year, unit,
                     value_iea = round(value_iea * fifelse(source_unit == "kt", 1000, 950.10)))]

rm(country_match)


# Bio-Ethanol -------------------------------------------------------------

eth <- merge(eth_eia[item %chin% c("ethanol production (1000 metric tons)", "ethanol production (Mmt)"),
                     .(area, area_code, year, value_eia, unit)],
             eth_iea, by = c("area_code", "area", "year", "unit"), all = TRUE)

eth[, year := as.integer(year)]

cat("Merging EIA and IEA ethanol - values chosen via `max(eia, iea)`.\n")
eth[, `:=`(value = pmax(value_eia, value_iea, na.rm = TRUE),
  value_eia = NULL, value_iea = NULL)]

eth <- area_merge(eth, orig = 62, dest = 238, pattern = "Ethiopia")
eth <- area_merge(eth, orig = 206, dest = 276, pattern = "Sudan")
eth <- area_fix(eth, regions)


# Store
saveRDS(eth, "data/tidy/eth_tidy.rds")
rm(eth, eth_eia, eth_iea)
