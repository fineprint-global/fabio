#' @title FABIO download
#'
#' @param file Files to download.
#' @param link Link(s) to download x from.
#' @param path Path to download to.
#' @param v Whether to be verbose.
#'
#' @return Vector of \link[utils]{download.file}'s values.
#'
#' @examples
#' \dontrun{
#' fa_dl(
#'   "Production_Crops_E_All_Data_(Normalized).zip",
#'   "http://fenixservices.fao.org/faostat/static/bulkdownloads/",
#'   "data/fao/"
#' )
#' }
fa_dl <- function(
  file, link, path, v = TRUE) {

  dl <- paste0(link, file)
  dest <- paste0(path, file)

  out <- vector("integer", length(file))
  for(i in seq_along(file)) {
    # if(!file.exists(dest[i])) {
      out[i] <- download.file(dl[i], dest[i], method = "auto")
    # } else if(v) cat("Skipping download, already found:", file[i], "\n")
  }

  out
}

#' @title FABIO extract to RDS
#' @description Extract CSV files from a ZIP archive and convert them to RDS.
#' Handles multiple ZIP files with one CSV each or a single ZIP with multiple
#' CSV files.
#'
#' @param zip Path to the ZIP archive to extract from and to.
#' @param path_out Path to write RDS files to.
#' @param name Name of the RDS file to write.
#' @param extr File to extract from the ZIP archive. If not set and there are
#' multiple files only the first one will be extracted. Set to NULL or an empty
#' string to try extracting all. See \link[utils]{unzip} for further details.
#' @param col_types List of vectors with classes for \link[data.table]{fread}.
#' @param stack Whether to stack the CSV files via \link[data.table]{rbindlist}.
#' @param rm Whether to remove the extracted CSV files.
#' @param v Whether to be verbose.
#' @param ... Fed into \link[utils]{unzip}.
#'
#' @return Vector with created RDS files.
#'
#' @importFrom data.table fread rbindlist
#'
#' @examples
#' \dontrun{
#' fa_extract(
#'   "data/fao/GlobalProduction_2018.1.2.zip",
#'   "data/fao/",
#'   "fish_raw",
#'   extr = "TS_FI_PRODUCTION.csv"
#' )
#' }
fa_extract <- function(
  path_in, files, path_out, name, extr = NULL,
  col_types = NULL, stack = FALSE, read_method = NULL,
  rm = TRUE, v = TRUE, ...) {

  zip = paste0(path_in, files)
  
  if(length(zip) == 1 && length(extr) > 1 || is.null(extr)) {
    if(v) cat("Extracting multiple files from a single ZIP archive\n")
    csv <- unzip(zip, extr, exdir = gsub("(.*)/", "\\1", path_out))
    
    junk_patterns <- c("\\.DS_Store$", "^__MACOSX", "\\._")
    csv <- csv[!grepl(paste(junk_patterns, collapse = "|"), csv)]
    
  } else {
    if(v) cat("Extracting single files from multiple ZIP archives\n")
    csv <- vector("character", length(zip))
    for(i in seq_along(zip)) {
      if(is.na(extr[i]) || nchar(extr[i]) == 0) {
        extr[i] <- unzip(zip[i], list = TRUE)[[1]][1]
      }
      # if(file.info(zip[i])$size > 200000000) {
        csv[i] <- paste0(path_out, ifelse(!is.na(extr[i]), extr[i], sub("zip", "csv", zip[i])))
        if(grepl("\\(|\\)", zip[i])) file.rename(zip[i], gsub("\\(|\\)", "", zip[i]))
        decompress_file(path_out, gsub("\\(|\\)", "", files[i]))
      # } else { csv[i] <- unzip(zip[i], extr[i], exdir = gsub("(.*)/", "\\1", path_out)) }
    }
  }
  
  rds <- vector("list", length(csv))
  for(i in seq_along(csv)) {
    cat("Reading:", csv[i], "\n")
    if(is.null(read_method) || read_method[i] == "fread") {
      rds[[i]] <- data.table::fread(csv[i], colClasses = col_types[[i]])
    } else if (read_method[i] == "read_csv") {
      rds[[i]] <- as.data.table(readr::read_csv(csv[i]))
    } else if (read_method[i] == "read_xlsx") {
    sheet <- if(!is.null(col_types[[i]]$sheet)) col_types[[i]]$sheet else 1
    rds[[i]] <- as.data.table(readxl::read_excel(csv[i], sheet = sheet))
    } else {stop("Wrong read_method specified for", csv[i], ". Must be either 'fread', 'read_csv', or 'read_xlsx'. If read_method is NULL, fread is used by default. \n")}
  }

  if(stack) {
    dest_rds <- paste0(path_out, name, ".rds")
    if(v) cat("Stacking CSV files via data.table::rbindlist()")
    saveRDS(data.table::rbindlist(rds), dest_rds)
  } else {
    dest_rds <- paste0(path_out, tools::file_path_sans_ext(basename(csv)), ".rds")
    for(i in seq_along(csv)) saveRDS(rds[[i]], dest_rds[i])
  }

  if(rm) file.remove(csv)

  dest_rds
}


#' @title Extract zipped files >= 4GB
#' @description Extract files >= 4GB from a ZIP archive without truncation.
#'
#' @param directory Path to the folder containing the ZIP archive.
#' @param file File name of the ZIP archive.
#' @param .file_cache Allows to skip uncompression.
#'
#' @return Unzipped content of a ZIP archive.
#'
#' @examples
#' \dontrun{
#' decompress_file(
#'   "./input/fao/",
#'   "GlobalProduction_2018.1.2.zip"
#' )
#' }
#' @source https://stackoverflow.com/questions/42740206/r-possible-truncation-of-4gb-file
decompress_file <- function(directory, file, .file_cache = FALSE) {

  if (.file_cache == TRUE) {
    print("decompression skipped")
  } else {

    # Set working directory for decompression
    # simplifies unzip directory location behavior
    wd <- getwd()
    setwd(directory)

    # Run decompression
    decompression <-
      system2("unzip",
              args = c("-o", # include override flag
                       file),
              stdout = TRUE)

    # uncomment to delete archive once decompressed
    # file.remove(file)

    # Reset working directory
    setwd(wd); rm(wd)

    # Test for success criteria
    # change the search depending on
    # your implementation
    if (grepl("Warning message", tail(decompression, 1))) {
      print(decompression)
    }
  }
}


# Read the public EIA International bulk series for annual ethanol production.
read_eia_ethanol <- function(archive, years) {
  # readLines() can try to seek, which an unz() connection cannot do.
  extract_dir <- tempfile("fabio-eia-")
  if (!dir.create(extract_dir)) stop("Could not create a temporary directory for the EIA archive.")
  on.exit(unlink(extract_dir, recursive = TRUE), add = TRUE)
  member <- utils::unzip(archive, files = "INTL.txt", exdir = extract_dir)
  if (length(member) != 1L || !file.exists(member)) {
    stop("Could not extract INTL.txt from the EIA archive: ", archive, call. = FALSE)
  }
  lines <- readLines(member, warn = FALSE, encoding = "UTF-8")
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
