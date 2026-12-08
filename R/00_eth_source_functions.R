# Read the public EIA International bulk series for annual ethanol production.
read_eia_ethanol <- function(archive, years) {
  con <- unz(archive, "INTL.txt", open = "r")
  on.exit(close(con))
  lines <- readLines(con, warn = FALSE)
  # Use country series IDs. Regional aggregates can share a geography field
  # with a country, for example EIA's South Korea and other OECD Asia series.
  series <- grep('"series_id"\\s*:\\s*"INTL\\.80-1-[A-Z]{3}-MT\\.A"',
                 lines, value = TRUE, perl = TRUE)
  if (!length(series)) stop("The EIA archive contains no annual ethanol production series.")

  observations <- rbindlist(lapply(series, function(line) {
    record <- jsonlite::fromJSON(line, simplifyVector = FALSE)
    if (!identical(record$units, "1000 metric tons")) {
      stop("Unexpected units for EIA series ", record$series_id, ".")
    }
    data.table(
      iso3c = sub("^INTL\\.80-1-([A-Z]{3})-MT\\.A$", "\\1", record$series_id),
      area_name = sub(", Annual$", "", sub("^Ethanol production, ", "", record$name)),
      year = vapply(record$data, function(obs) as.character(obs[[1L]]), character(1)),
      # EIA uses non-numeric markers for unavailable values and 0 for reported zeros.
      value = suppressWarnings(as.numeric(vapply(record$data, function(obs) {
        if (is.null(obs[[2L]])) NA_character_ else as.character(obs[[2L]])
      }, character(1))))
    )
  }))
  if (anyDuplicated(observations, by = c("iso3c", "year"))) {
    stop("Duplicate country-years in the EIA ethanol production series.")
  }

  requested <- as.character(years)
  missing_years <- setdiff(requested, observations[!is.na(value), unique(year)])
  if (length(missing_years)) {
    warning("No EIA ethanol production observations for ", paste(missing_years, collapse = ", "),
            ". Leaving those values missing.", call. = FALSE)
  }

  observations[, item := "ethanol production (1000 metric tons)"]
  wide <- dcast(observations, iso3c + item + area_name ~ year, value.var = "value")
  for (year in setdiff(requested, names(wide))) set(wide, j = year, value = NA_real_)
  wide[, c("iso3c", "item", "area_name", requested), with = FALSE]
}

# Read a delimited IEA World Energy Statistics export that includes SDMX codes.
read_iea_ethanol <- function(input, years) {
  columns <- c("COUNTRY", "ENERGY_BALANCE_FLOW", "ENERGY_PRODUCT", "FREQUENCY",
               "TIME_PERIOD", "UNIT", "OBS_VALUE")
  records <- fread(input, colClasses = "character", na.strings = c("", "NA", "..", "x", "c"))
  if (!all(columns %in% names(records))) {
    stop("Expected an IEA World Energy Statistics SDMX-CSV export with codes and units.")
  }
  production <- records[ENERGY_BALANCE_FLOW == "INDPROD" & ENERGY_PRODUCT == "BIOGASOLINE" &
                          FREQUENCY == "A"]
  if (!nrow(production)) {
    stop("The IEA export contains no annual BIOGASOLINE / INDPROD records.", call. = FALSE)
  }
  selected <- production[TIME_PERIOD %in% as.character(years)]
  if (!nrow(selected)) {
    stop("The IEA biogasoline export covers ", paste(sort(unique(production$TIME_PERIOD)), collapse = ", "),
         ". None of those years are in the requested FABIO years.", call. = FALSE)
  }
  if (!identical(unique(selected[!is.na(OBS_VALUE), UNIT]), "KT")) {
    stop("Expected IEA annual biogasoline production in kilotonnes for the requested years.")
  }

  # IEA .Stat Suite COUNTRY codes differ from ISO3. See the WORLDBES codelist in
  # https://www.iea.org/files/1b3eb90a-3c77-476a-bc87-11b21510c1bf/SDMX_documentation_World_energy_balances_statistics.zip
  countries <- fread("inst/conc_iea_sdmx_country.csv")
  selected <- merge(countries, selected, by = "COUNTRY")
  result <- selected[, .(iso3c, Time = TIME_PERIOD, Biogasoline = as.numeric(OBS_VALUE),
                         source_unit = "kt")]
  if (!nrow(result) || anyDuplicated(result, by = c("iso3c", "Time"))) {
    stop("Expected unique IEA biogasoline observations by country and year.")
  }
  result
}
