# ============================================================================
# 00_9_prep_value_added.R
# ----------------------------------------------------------------------------
#
# Staged artifacts (all under input/value_added/ = VA_VALUE_ADDED_INPUT_DIR):
#   Brazil_SUTs/68_tab1_YYYY.xls   IBGE nivel-68 TRU Supply (Recursos) per year
#   Brazil_SUTs/68_tab2_YYYY.xls   IBGE nivel-68 TRU Use     (Usos)     per year
#   Canada_SUTs/cansim_canada_use_va_basic.csv
#   Canada_SUTs/cansim_canada_supply_make_numerators.csv
#   Canada_SUTs/cansim_canada_supply_make_denominators.csv
#   Canada_SUTs/cansim_canada_avail_years.csv
#   Chile_SUTs/CHL_COU_YYYY.xlsx   Banco Central de Chile COU per year
#   Peru_SUTs/PER_COU_YYYY.xlsx, PER_MPROD_YYYY.xlsx     INEI COU + Make matrix
#   Ecuador_SUTs/ECU_TOU_base2007.xlsx, ECU_TOU_base2018.xlsx, ECU_MEI_base2018.xlsx
#   Guatemala_SUTs/GTM_COU.xlsx                          Banguat, all years
#   DominicanRep_SUTs/DOM_COU_<from>_<to>.xlsx           BCRD, one per reference year
#   CostaRica_SUTs/CRI_COU_YYYY.xlsx|xlsm                via ECLAC/CEPAL repository
#   ElSalvador_SUTs/SLV_COU.xlsx, Nicaragua_SUTs/NIC_COU.xlsx   via ECLAC/CEPAL
#   Colombia_SUTs/COL_COU.xlsx                           DANE via ECLAC/CEPAL, 2014-...
#   (each directory from Chile_SUTs down also gets a <ISO3>_manifest.csv)
#   oecd_sut_use_valueadded.csv    OECD SDMX T1600 (year-bounded)
#   eurostat_nama_10_a64.csv       whole Eurostat NAMA (nama_10_a64) table
# ============================================================================

library(data.table)
source("R/00_value_added_config.R")

# Staged-input paths/templates are defined ONCE in R/00_value_added_config.R
# (the writer here and the readers in 14_3 / 14_4 share that single source of
# truth). Bound to the short local names below so the staging code reads cleanly.
BRA_SUT_DIR          <- VA_BRA_SUT_DIR
BRA_SUPPLY_FILE_FMT  <- VA_BRA_SUPPLY_FILE_FMT
BRA_USE_FILE_FMT     <- VA_BRA_USE_FILE_FMT

CAN_CACHE_DIR        <- VA_CAN_SUT_DIR
CAN_USE_CSV          <- VA_CAN_USE_CSV
CAN_NUM_CSV          <- VA_CAN_NUM_CSV
CAN_DEN_CSV          <- VA_CAN_DEN_CSV
CAN_AVAIL_CSV        <- VA_CAN_AVAIL_CSV

OECD_SUT_CSV         <- VA_OECD_SUT_CSV
EUROSTAT_NAMA_CSV    <- VA_EUROSTAT_NAMA_CSV


# ============================================================================
# 1. BRAZIL — IBGE nivel-68 TRU workbooks
# ============================================================================
# Discover the newest IBGE reference vintage carrying a nivel-68 TRU zip, then
# download + unpack the per-year .xls pairs into BRA_SUT_DIR (overwriting).

BRA_IBGE_SCN_BASE <- Sys.getenv(
  "BRA_IBGE_SCN_BASE",
  "https://ftp.ibge.gov.br/Contas_Nacionais/Sistema_de_Contas_Nacionais/")
BRA_IBGE_TRU_SUB  <- "tabelas_xls/tabelas_de_recursos_e_usos/"
BRA_IBGE_NIVEL    <- "68"

#' Read an Apache-style IBGE directory index and return its hrefs.
.bra_read_index <- function(u) {
  con  <- url(u, open = "r", encoding = "latin1")
  on.exit(close(con), add = TRUE)
  html <- tryCatch(paste(readLines(con, warn = FALSE), collapse = "\n"),
                   error = function(e) "")
  h <- regmatches(html, gregexpr('href="[^"]+"', html, perl = TRUE,
                                 useBytes = TRUE))[[1]]
  sub('^href="', "", sub('"$', "", h))
}

#' Discover the newest IBGE reference folder carrying a nivel-68 TRU zip.
discover_ibge_nivel68 <- function() {
  refs <- .bra_read_index(BRA_IBGE_SCN_BASE)
  refs <- sub("/$", "", refs[grepl("^[0-9]{4}/$", refs)])
  refs <- sort(as.integer(refs), decreasing = TRUE)
  for (ry in refs) {
    files <- .bra_read_index(paste0(BRA_IBGE_SCN_BASE, ry, "/", BRA_IBGE_TRU_SUB))
    zip68 <- files[grepl(sprintf("nivel_?%s.*\\.zip$", BRA_IBGE_NIVEL),
                         files, ignore.case = TRUE)]
    if (length(zip68)) {
      z   <- zip68[[1L]]
      yrs <- as.integer(unlist(regmatches(z, gregexpr("[0-9]{4}", z))))
      return(list(ref = ry,
                  zip_url  = paste0(BRA_IBGE_SCN_BASE, ry, "/", BRA_IBGE_TRU_SUB, z),
                  zip_name = z,
                  years    = if (length(yrs) >= 2) seq(min(yrs), max(yrs)) else yrs))
    }
  }
  NULL
}

#' EAGER Brazil stage: always re-download the IBGE archive and overwrite the
#' per-year .xls pairs in BRA_SUT_DIR (restricted to the FABIO-coupled range).
stage_brazil_suts <- function() {
  bra_years <- min(VA_KEEP_YEARS):VA_BRA_SUT_MAX_YEAR     # coupled to FABIO years
  va_ensure_dir(BRA_SUT_DIR)
  message(sprintf("  Brazil: fetching IBGE nivel-%s TRU archive for %s ...",
                  BRA_IBGE_NIVEL, paste(range(bra_years), collapse = "\u2013")))
  
  hit <- discover_ibge_nivel68()
  if (is.null(hit))
    stop("No nivel-", BRA_IBGE_NIVEL, " zip found under any IBGE reference folder; ",
         "IBGE may have changed its layout (check BRA_IBGE_SCN_BASE / BRA_IBGE_TRU_SUB).")
  message(sprintf("  Brazil: newest IBGE archive = reference %d, %s (years %s).",
                  hit$ref, hit$zip_name, paste(range(hit$years), collapse = "\u2013")))
  # FABIO-year check (informational): IBGE running past the reviewed ceiling.
  if (length(hit$years) && max(hit$years) > VA_BRA_SUT_MAX_YEAR)
    message(sprintf(paste0(
      "  Brazil NOTE: IBGE now publishes through %d but VA_BRA_SUT_MAX_YEAR is %d. ",
      "Review the concordance / VA-sheet labels for the new vintage before raising ",
      "the cap in 00_value_added_config.R."), max(hit$years), VA_BRA_SUT_MAX_YEAR))
  
  tmp <- tempfile(fileext = ".zip"); ex <- tempfile(); dir.create(ex)
  old_to <- getOption("timeout"); options(timeout = max(600, old_to))
  on.exit({ unlink(tmp); unlink(ex, recursive = TRUE); options(timeout = old_to) },
          add = TRUE)
  utils::download.file(hit$zip_url, tmp, mode = "wb", quiet = FALSE)
  utils::unzip(tmp, exdir = ex)
  
  found <- list.files(ex, pattern = "^68_tab[12]_[0-9]{4}\\.xls$",
                      recursive = TRUE, full.names = TRUE)
  if (!length(found))
    stop("Downloaded ", hit$zip_name, " but found no 68_tab[12]_YYYY.xls inside.")
  # Keep only the FABIO-coupled years; overwrite whatever is on disk.
  fyear <- as.integer(sub("^68_tab[12]_([0-9]{4})\\.xls$", "\\1", basename(found)))
  found <- found[fyear %in% bra_years]
  if (!length(found))
    stop("IBGE archive ", hit$zip_name, " covers none of the requested year(s): ",
         paste(range(bra_years), collapse = "\u2013"), ".")
  ok <- file.copy(found, file.path(BRA_SUT_DIR, basename(found)), overwrite = TRUE)
  message(sprintf("  Brazil: staged %d workbook(s) into %s.", sum(ok), BRA_SUT_DIR))
  
  staged_years <- sort(unique(as.integer(
    sub("^68_tab[12]_([0-9]{4})\\.xls$", "\\1", basename(found)))))
  missing <- setdiff(bra_years, staged_years)
  if (length(missing))
    message(sprintf("  Brazil NOTE: archive does not cover requested year(s): %s.",
                    paste(missing, collapse = ", ")))
  invisible(staged_years)
}


# ============================================================================
# 2. CANADA — StatCan Detail SUT (cansim 36-10-0478-01) -> plain slice CSVs
# ============================================================================
# Download the WHOLE table fresh into the cansim sqlite cache, run the three
# parameterized slices (Use VA / Supply numerators / Supply denominators) plus
# the year-availability list, and write each as a plain CSV that 14_3 reads
# with NO cansim dependency.
#
# The thin "pull" functions below (collect + normalize a lazy sqlite query) live
# HERE because they touch the network/DB. The downstream-shared, network-free
# parsers (nrm_label, clean_ioic_code, split_product_code, detect_sut_columns,
# prep_supply_numerators) live in 00_value_added_helpers.R so both this script
# and 14_3 use one definition.

CAN_CANSIM_TABLE  <- "36-10-0478-01"
CAN_CONC_PATH     <- VA_CONC_CANADA_SUT   # shared with 14_3; defined in config
CAN_USE_VALUE     <- "Use"
CAN_SUPPLY_VALUE  <- "Supply"
CAN_BASIC_PRICE   <- "Basic price"
CAN_GEO_VALUE     <- "Canada"
CAN_LABOUR_LABELS  <- c("Wages and salaries",
                        "Employers' social contributions",
                        "Employers\u2019 social contributions")
CAN_CAPITAL_LABELS <- c("Gross operating surplus", "Gross mixed income")
CAN_TLS_POS_LABELS <- c("Taxes on production")
CAN_TLS_NEG_LABELS <- c("Subsidies on production")

# collect a lazy cansim sqlite query and normalize values (across cansim vintages)
collect_norm <- function(q) {
  if ("collect_and_normalize" %in% getNamespaceExports("cansim")) {
    cansim::collect_and_normalize(q)
  } else {
    cansim::normalize_cansim_values(dplyr::collect(q))
  }
}

#' Distinct `Product` dimension, parsed once.
.can_prod_dim_env <- new.env(parent = emptyenv())
product_dimension <- function(con) {
  if (is.null(.can_prod_dim_env$dt)) {
    pd <- as.data.table(dplyr::collect(dplyr::distinct(con, Product)))
    .can_prod_dim_env$dt <- split_product_code(pd[[1L]])   # split_product_code: helpers
  }
  .can_prod_dim_env$dt
}
products_for_codes  <- function(con, codes)
  product_dimension(con)[ioic_code %in% codes, product_full]
products_for_labels <- function(con, labels) {
  pd <- product_dimension(con)
  pd[nrm_label(bare_label) %in% nrm_label(labels), product_full]   # nrm_label: helpers
}

#' Open (download/cache) the Detail SUT fresh and return a lazy dbplyr handle.
#' refresh = TRUE: EAGER re-download, overwriting the cansim sqlite cache.
open_sut <- function(table = CAN_CANSIM_TABLE) {
  message("  Canada: downloading cansim Detail SUT ", table,
          " (sqlite, fresh) ...")
  if ("get_cansim_connection" %in% getNamespaceExports("cansim")) {
    cansim::get_cansim_connection(table, format = "sqlite", refresh = TRUE)
  } else {
    cansim::get_cansim_sqlite(table)
  }
}

# ── Canada pull functions (collect + normalize a thin slice; no processing) ──
pull_use_va_raw <- function(con, year_chr) {
  va_labels  <- unique(c(CAN_LABOUR_LABELS, CAN_CAPITAL_LABELS,
                         CAN_TLS_POS_LABELS, CAN_TLS_NEG_LABELS))
  va_members <- products_for_labels(con, va_labels)
  if (length(va_members) == 0L)
    stop("No `Product` members matched the VA primary-input labels even after ",
         "stripping the bracketed IOIC suffix \u2014 inspect ",
         "product_dimension(con)$bare_label and the LABOUR/CAPITAL/TLS labels.")
  q <- con |>
    dplyr::filter(GEO == CAN_GEO_VALUE,
                  `Supply and use` == CAN_USE_VALUE,
                  Valuation        == CAN_BASIC_PRICE,
                  Product %in% va_members,
                  REF_DATE %in% year_chr)
  as.data.table(collect_norm(q))
}
pull_supply_by_products <- function(con, product_codes, year_chr) {
  prod_members <- products_for_codes(con, product_codes)
  if (length(prod_members) == 0L)
    stop("No `Product` members matched the concordance IOIC codes \u2014 check that ",
         "sut_item_code values (e.g. MPG327302) match product_dimension(con)$ioic_code.")
  q <- con |>
    dplyr::filter(GEO == CAN_GEO_VALUE,
                  `Supply and use` == CAN_SUPPLY_VALUE,
                  Valuation        == CAN_BASIC_PRICE,
                  Product %in% prod_members,
                  REF_DATE %in% year_chr) |>
    dplyr::mutate(product_raw = Product, industry_raw = Industry)
  as.data.table(collect_norm(q))
}
pull_supply_by_industries <- function(con, industries, year_chr) {
  q <- con |>
    dplyr::filter(GEO == CAN_GEO_VALUE,
                  `Supply and use` == CAN_SUPPLY_VALUE,
                  Valuation        == CAN_BASIC_PRICE,
                  Industry %in% industries,
                  REF_DATE %in% year_chr)
  as.data.table(collect_norm(q))
}

#' EAGER Canada stage: fresh DB download, three slices + availability -> CSV.
stage_canada_suts <- function() {
  if (!requireNamespace("cansim", quietly = TRUE))
    stop("Package 'cansim' is required to stage the Canada SUTs but is not installed.")
  if (!requireNamespace("dplyr", quietly = TRUE))
    stop("Package 'dplyr' is required to stage the Canada SUTs but is not installed.")
  va_ensure_dir(CAN_CACHE_DIR)
  .can_prod_dim_env$dt <- NULL   # reset the parsed-dimension cache for a fresh DB
  
  requested_years <- VA_KEEP_YEARS                     # coupled to FABIO years
  con <- open_sut(CAN_CANSIM_TABLE)
  
  # Concordance product codes (same load the 14_3 driver uses).
  item_conc_a <- load_item_conc(CAN_CONC_PATH, "A", "CAN_SUT_code", "CAN_SUT_item",
                                out_code = "sut_item_code", out_item = "sut_item")
  item_conc_c <- load_item_conc(CAN_CONC_PATH, "C", "CAN_SUT_code", "CAN_SUT_item",
                                out_code = "sut_item_code", out_item = "sut_item")
  conc_all <- unique(rbindlist(list(item_conc_a, item_conc_c))[, .(sut_item_code, sut_item)])
  
  # Availability: which years the table actually publishes (local DB query).
  ay <- con |>
    dplyr::filter(GEO == CAN_GEO_VALUE) |>
    dplyr::distinct(REF_DATE) |>
    dplyr::collect()
  avail_years <- sort(unique(as.integer(ay$REF_DATE)))
  use_years   <- intersect(requested_years, avail_years)
  if (length(use_years) == 0L)
    stop("None of VA_KEEP_YEARS [", paste(range(requested_years), collapse = "\u2013"),
         "] are in the cansim table (available: ",
         paste(range(avail_years), collapse = "\u2013"), ").")
  if (!all(requested_years %in% avail_years))
    message(sprintf("  Canada NOTE: requested %s; cansim coverage %s \u2014 staging %s.",
                    paste(range(requested_years), collapse = "\u2013"),
                    paste(range(avail_years),     collapse = "\u2013"),
                    paste(range(use_years),       collapse = "\u2013")))
  year_chr <- as.character(use_years)
  fwrite(data.table(avail_year = avail_years), CAN_AVAIL_CSV)
  message(sprintf("  Canada: availability years \u2192 %s.", basename(CAN_AVAIL_CSV)))
  
  # (a) Use-table VA by industry.
  message("  Canada: pulling Use-table VA slice (Basic price) ...")
  use_raw <- pull_use_va_raw(con, year_chr)
  fwrite(use_raw, CAN_USE_CSV)
  message(sprintf("  Canada: %d Use rows \u2192 %s.", nrow(use_raw), basename(CAN_USE_CSV)))
  
  # (b) Make-matrix numerators for the concordance products.
  message("  Canada: pulling Supply (Make) numerator slice ...")
  num_raw <- pull_supply_by_products(con, conc_all$sut_item_code, year_chr)
  fwrite(num_raw, CAN_NUM_CSV)
  message(sprintf("  Canada: %d numerator rows \u2192 %s.", nrow(num_raw), basename(CAN_NUM_CSV)))
  
  # (c) Make-matrix denominators (industries that make the concordance products).
  #     needed_industries_raw is derived from the numerator slice via the shared
  #     prep_supply_numerators() (helpers) — the same derivation 14_3 uses.
  sup_prep <- prep_supply_numerators(num_raw, conc_all$sut_item_code,
                                     conc_all$sut_item, use_years)
  needed_industries_raw <- sort(unique(sup_prep$industry_raw))
  message(sprintf("  Canada: %d make-industry member string(s); pulling denominator slice ...",
                  length(needed_industries_raw)))
  den_raw <- pull_supply_by_industries(con, needed_industries_raw, year_chr)
  fwrite(den_raw, CAN_DEN_CSV)
  message(sprintf("  Canada: %d denominator rows \u2192 %s.", nrow(den_raw), basename(CAN_DEN_CSV)))
  
  invisible(use_years)
}


# ============================================================================
# 3. OECD — SUT "Use, Value added and its components by activity" (T1600)
# ============================================================================
# SDMX csvfilewithlabels export, year-bounded to range(VA_WORKING_YEARS).

.oecd_sut_url <- function(years = VA_WORKING_YEARS) {
  override <- Sys.getenv("OECD_SUT_URL", "")
  if (nzchar(override)) return(override)
  url <- paste0("https://sdmx.oecd.org/public/rest/data/",
                "OECD.SDD.NAD,DSD_NASU@DF_USEVA_T1600,2.0/all",
                "?dimensionAtObservation=AllDimensions&format=csvfilewithlabels")
  if (length(years))
    url <- sprintf("%s&startPeriod=%d&endPeriod=%d", url, min(years), max(years))
  url
}

#' EAGER OECD stage: always re-download the year-bounded SUT CSV (overwrite).
stage_oecd_sut <- function() {
  if (!requireNamespace("curl", quietly = TRUE))
    stop("Package 'curl' is required to stage the OECD SUT but is not installed.")
  va_ensure_dir(dirname(OECD_SUT_CSV))
  url <- .oecd_sut_url(VA_WORKING_YEARS)
  message("  OECD: fetching SUT from OECD SDMX ...\n    ", url)
  tmp <- tempfile(fileext = ".csv")
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  h <- curl::new_handle(timeout = 1800L)
  curl::handle_setheaders(h, Accept = "application/vnd.sdmx.data+csv; charset=utf-8")
  curl::curl_download(url, tmp, handle = h, quiet = FALSE)
  if (file.size(tmp) < 1e5)
    stop("OECD SUT download looks truncated (", file.size(tmp), " bytes). ",
         "Check OECD_SUT_URL / the SDMX endpoint.")
  ok <- file.copy(tmp, OECD_SUT_CSV, overwrite = TRUE)
  if (!ok) stop("Could not write OECD SUT cache to ", OECD_SUT_CSV)
  message(sprintf("  OECD: written %s (%.0f MB).", basename(OECD_SUT_CSV),
                  file.size(OECD_SUT_CSV) / 1e6))
  invisible(OECD_SUT_CSV)
}


# ============================================================================
# 4. EUROSTAT — National accounts by activity (nama_10_a64), whole table
# ============================================================================
# 14_4 filters this table by na_item / nace_r2 / unit downstream, so the whole
# table is staged once. time_format="num" gives a numeric `time` year column,
# which 14_4 already maps to TIME_PERIOD on read.

EU_NAMA_TABLE <- "nama_10_a64"

#' EAGER Eurostat stage: always re-fetch the whole NAMA table (overwrite).
stage_eurostat_nama <- function() {
  if (!requireNamespace("eurostat", quietly = TRUE))
    stop("Package 'eurostat' is required to stage the Eurostat NAMA table but ",
         "is not installed. install.packages('eurostat') to enable the Eurostat ",
         "fallback fill / diagnostic in 14_4.")
  va_ensure_dir(dirname(EUROSTAT_NAMA_CSV))
  message("  Eurostat: fetching ", EU_NAMA_TABLE, " (whole table) ...")
  nama <- as.data.table(eurostat::get_eurostat(EU_NAMA_TABLE, time_format = "num"))
  if (!nrow(nama)) stop("Eurostat returned an empty ", EU_NAMA_TABLE, " table.")
  fwrite(nama, EUROSTAT_NAMA_CSV)
  message(sprintf("  Eurostat: written %s (%d rows).",
                  basename(EUROSTAT_NAMA_CSV), nrow(nama)))
  invisible(EUROSTAT_NAMA_CSV)
}


# ============================================================================
# 5. NATIONAL SUT WORKBOOKS — shared staging helpers (sections 6 and 7)
# ============================================================================
# The statistical offices and central banks of sections 6 and 7 publish their
# supply-use tables as plain Excel workbooks. These helpers are shared by every
# such stage:
#   * a missing file is often answered with a REDIRECT TO AN HTML ERROR PAGE
#     (HTTP 200), not a 404, so success is judged from the bytes received
#     (.xlsx = zip magic "PK", .xls = OLE2 magic D0 CF 11 E0), never the status;
#   * several offices overwrite / re-vintage files silently, so each stage
#     writes a manifest (source URL, size, md5, download date) next to the files.

#' TRUE if `path` starts with the magic bytes of an .xlsx/.xlsm (zip) or .xls (OLE2).
.va_is_workbook <- function(path) {
  if (!file.exists(path) || file.size(path) < 2048) return(FALSE)
  b <- readBin(path, "raw", n = 4L)
  identical(b[1:2], as.raw(c(0x50, 0x4B))) ||
    identical(b, as.raw(c(0xD0, 0xCF, 0x11, 0xE0)))
}

#' Try each candidate URL in order; keep the first that returns a real workbook.
#' Returns the URL used, or NA_character_ if none did. Never stops.
.va_fetch_workbook <- function(urls, dest) {
  for (u in urls) {
    tmp <- tempfile(fileext = paste0(".", tools::file_ext(dest)))
    ok <- tryCatch({
      suppressWarnings(utils::download.file(u, tmp, mode = "wb", quiet = TRUE))
      .va_is_workbook(tmp)
    }, error = function(e) FALSE)
    if (isTRUE(ok)) {
      file.copy(tmp, dest, overwrite = TRUE); unlink(tmp)
      return(u)
    }
    unlink(tmp)
  }
  NA_character_
}

#' Read a small text resource (HTML page / JSON index) into one string.
#' Returns NULL if it cannot be fetched. Never stops.
.va_fetch_text <- function(url) {
  tmp <- tempfile(); on.exit(unlink(tmp), add = TRUE)
  ok <- tryCatch({
    suppressWarnings(utils::download.file(url, tmp, mode = "wb", quiet = TRUE)); TRUE
  }, error = function(e) FALSE)
  if (!ok || !file.exists(tmp) || file.size(tmp) == 0) return(NULL)
  paste(readLines(tmp, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

#' One manifest row for a staged file.
.va_manifest_row <- function(dest, url)
  data.table(file = basename(dest), url = url, bytes = file.size(dest),
             md5 = unname(tools::md5sum(dest)),
             downloaded = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))

.va_manifest_path <- function(dir, iso3) file.path(dir, paste0(iso3, "_manifest.csv"))

#' Download a set of workbooks into `dir`. `jobs` is a list of
#' list(file = <staged basename>, urls = <candidate URLs, in order>).
#' Writes the manifest; returns the basenames that were staged.
.va_stage_workbooks <- function(iso3, dir, jobs) {
  va_ensure_dir(dir)
  old_to <- getOption("timeout"); options(timeout = max(600, old_to))
  on.exit(options(timeout = old_to), add = TRUE)
  rows <- list()
  for (j in jobs) {
    dest <- file.path(dir, j$file)
    used <- .va_fetch_workbook(j$urls, dest)
    if (is.na(used)) {
      message(sprintf("    [%s] not available (no candidate URL returned a workbook).", j$file))
      next
    }
    rows[[length(rows) + 1L]] <- .va_manifest_row(dest, used)
  }
  if (!length(rows)) return(character(0))
  man <- .va_write_manifest(rows, .va_manifest_path(dir, iso3))
  # One line per stage; the source URL of every file is in the manifest.
  message(sprintf("    %d of %d workbook(s) staged (%.1f MB) into %s; sources in %s.",
                  nrow(man), length(jobs), sum(man$bytes) / 1e6, dir,
                  basename(.va_manifest_path(dir, iso3))))
  man$file
}

#' Write the per-stage download manifest (one row per staged file).
.va_write_manifest <- function(rows, path) {
  man <- rbindlist(rows, use.names = TRUE, fill = TRUE)
  fwrite(man, path)
  invisible(man)
}


# ============================================================================
# 6. CHILE — Banco Central de Chile COU workbooks (111 x 176/181)
# ============================================================================
# One workbook per year, from the bank's statistics file server. The public
# website (www.bcentral.cl) sits behind a bot wall; si3.bcentral.cl serves the
# same workbooks as plain static files.
#   2010-2012  benchmark 2008  (111 x 176)  Cuadros_<Y>_111x176.xlsx
#   2013       benchmark 2013  (111 x 181)  CdeR2013_Cuadros_111x181.xlsx
#   2014-2017  benchmark 2013  (111 x 181)  <Y>_Cuadros_111x181.xlsx
#   2018-...   benchmark 2018  (111 x 181)  <Y>_Cuadros_111x181.xlsx, in the
#              Anuario folder pinned by VA_CHL_ANUARIO_VINTAGE (config)
# Every year is staged under the uniform name VA_CHL_FILE_FMT so 14_3 does not
# need to know any of this. Years the bank has not published yet are reported
# and skipped (14_3 then simply has no Chile value for them).

CHL_SI3_BASE <- Sys.getenv(
  "CHL_SI3_BASE", "https://si3.bcentral.cl/estadisticas/Principal1")

#' Candidate URLs for one year, in order of preference.
.chl_cou_urls <- function(y) {
  b <- CHL_SI3_BASE
  if (y <= 2012L) {
    sprintf("%s/Excel/CCNN/anuales/xls/2008/Cuadros_%d_111x176.xlsx", b, y)
  } else if (y == 2013L) {
    c(sprintf("%s/Excel/CCNN/anuales/xls/2013/CdeR2013_Cuadros_111x181.xlsx", b),
      sprintf("%s/Excel/CCNN/cdr/xls/CdeR2013_Cuadros_111x181.xlsx", b),
      sprintf("%s/informes/AnuarioCCNN/excel2020/CdeR2013_Cuadros_111x181.xlsx", b))
  } else if (y <= 2017L) {
    c(sprintf("%s/informes/AnuarioCCNN/excel2020/%d_Cuadros_111x181.xlsx", b, y),
      sprintf("%s/Excel/CCNN/anuales/xls/2013/%d_Cuadros_111x181.xlsx", b, y))
  } else {
    sprintf("%s/informes/AnuarioCCNN/excel%d/%d_Cuadros_111x181.xlsx",
            b, VA_CHL_ANUARIO_VINTAGE, y)
  }
}

#' EAGER Chile stage: re-download every FABIO year's workbook (overwrite).
stage_chile_suts <- function() {
  chl_years <- as.integer(VA_KEEP_YEARS)
  jobs <- lapply(chl_years, function(y)
    list(file = sprintf(VA_CHL_FILE_FMT, y), urls = .chl_cou_urls(y)))
  got <- .va_stage_workbooks("CHL", VA_CHL_SUT_DIR, jobs)
  if (!length(got))
    stop("No Chile COU workbook could be downloaded. Check CHL_SI3_BASE / the ",
         "URL patterns in .chl_cou_urls() (the bank may have moved the files).")
  missing <- chl_years[!sprintf(VA_CHL_FILE_FMT, chl_years) %in% got]
  if (length(missing))
    message(sprintf("  Chile NOTE: no workbook for year(s): %s (not published in the pinned vintage %d, or moved).",
                    paste(missing, collapse = ", "), VA_CHL_ANUARIO_VINTAGE))
  invisible(setdiff(chl_years, missing))
}


# ============================================================================
# 7. OTHER NATIONAL SUT WORKBOOKS — Guatemala, Dominican Republic,
#    Ecuador, Peru (statistical office / central bank) and Costa Rica,
#    El Salvador, Nicaragua, Colombia (ECLAC/CEPAL repository)
# ============================================================================
# All OPTIONAL. Every file is staged under the uniform name set in
# 00_value_added_config.R, with a <ISO3>_manifest.csv next to it. Each source
# base URL can be overridden with an environment variable (named below) if an
# office moves its files. A file that cannot be fetched is reported and
# skipped; a copy staged by an earlier run is left in place.

# ---- Guatemala: Banco de Guatemala, one workbook, all years (ref. 2013) -----
# The bank overwrites this file in place when a year is added or revised.
GTM_COU_URL <- Sys.getenv("GTM_COU_URL", paste0(
  "https://www.banguat.gob.gt/sites/default/files/banguat/cuentasnac/PIB2013/",
  "4_Cuadros_de_Oferta_y_Utilizacion.xlsx"))

stage_guatemala_suts <- function() {
  got <- .va_stage_workbooks("GTM", VA_GTM_SUT_DIR,
                             list(list(file = VA_GTM_FILE, urls = GTM_COU_URL)))
  if (!length(got))
    stop("The Guatemala COU workbook could not be downloaded. Check GTM_COU_URL.")
  invisible(got)
}

# ---- Dominican Republic: Banco Central de la Rep. Dominicana ---------------
# Two workbooks (reference years 2007 and 2018), one sheet per year. The file
# names carry the year range (cou_2018_2022.xlsx) and change when a year is
# added, so the names are read from the bank's "sector real" page; the pinned
# names below are only the fallback if that page cannot be read.
DOM_COU_PAGE <- Sys.getenv("DOM_COU_PAGE",
                           "https://www.bancentral.gov.do/a/CustomView/2533-sector-real")
DOM_COU_FALLBACK <- paste0(
  "https://cdn.bancentral.gov.do/documents/estadisticas/sector-real/documents/",
  c("cou_2007_2017.xlsx", "cou_2018_2022.xlsx"))

stage_dominicanrep_suts <- function() {
  rx   <- "https?://[^\"' <>]*/cou_[0-9]{4}_[0-9]{4}\\.xlsx"
  html <- .va_fetch_text(DOM_COU_PAGE)
  urls <- if (is.null(html)) character(0) else unique(regmatches(html, gregexpr(rx, html))[[1L]])
  if (!length(urls)) {
    message("  Dominican Rep. NOTE: no COU link found on ", DOM_COU_PAGE,
            "; trying the pinned file names.")
    urls <- DOM_COU_FALLBACK
  }
  from <- as.integer(sub("^.*cou_([0-9]{4})_([0-9]{4})\\.xlsx$", "\\1", urls))
  to   <- as.integer(sub("^.*cou_([0-9]{4})_([0-9]{4})\\.xlsx$", "\\2", urls))
  jobs <- Map(function(u, a, b) list(file = sprintf(VA_DOM_FILE_FMT, a, b), urls = u),
              urls, from, to)
  got <- .va_stage_workbooks("DOM", VA_DOM_SUT_DIR, unname(jobs))
  if (!length(got))
    stop("No Dominican Republic COU workbook could be downloaded. Check DOM_COU_PAGE.")
  # A workbook whose range grew (2018_2022 -> 2018_2023) replaces the older one.
  got_from <- sub("^DOM_COU_([0-9]{4})_.*$", "\\1", got)
  old <- setdiff(list.files(VA_DOM_SUT_DIR, pattern = "^DOM_COU_[0-9]{4}_[0-9]{4}\\.xlsx$"), got)
  old <- old[sub("^DOM_COU_([0-9]{4})_.*$", "\\1", old) %in% got_from]
  if (length(old)) {
    unlink(file.path(VA_DOM_SUT_DIR, old))
    message("  Dominican Rep.: removed superseded workbook(s): ", paste(old, collapse = ", "))
  }
  invisible(got)
}

# ---- Ecuador: Banco Central del Ecuador -------------------------------------
# Base 2007 (2007-2020, used for the years before 2018): one workbook with
# supply, use and value added. Base 2018 (2018 on): supply/use workbook plus
# the industry accounts ("MEI") workbook that holds value added. The base-2018
# release tag is pinned in the config (VA_ECU_2018_RELEASE).
ECU_BCE_BASE <- Sys.getenv("ECU_BCE_BASE", "https://contenido.bce.fin.ec/documentos")

stage_ecuador_suts <- function() {
  an <- paste0(ECU_BCE_BASE, "/informacioneconomica/cuentasnacionales/anuales/")
  jobs <- list(
    list(file = VA_ECU_TOU2007_FILE, urls = paste0(
      ECU_BCE_BASE, "/PublicacionesNotas/Catalogo/CuentasNacionales/TOU2007-2020p_9digitos.xlsx")),
    list(file = VA_ECU_TOU2018_FILE, urls = sprintf("%smcn_tou_%s.xlsx", an, VA_ECU_2018_RELEASE)),
    list(file = VA_ECU_MEI2018_FILE, urls = sprintf("%smcn_mei_%s.xlsx", an, VA_ECU_2018_RELEASE)))
  got <- .va_stage_workbooks("ECU", VA_ECU_SUT_DIR, jobs)
  has07 <- VA_ECU_TOU2007_FILE %in% got
  has18 <- all(c(VA_ECU_TOU2018_FILE, VA_ECU_MEI2018_FILE) %in% got)
  if (!has07 && !has18)
    stop("No usable Ecuador workbook could be downloaded. Check ECU_BCE_BASE and ",
         "VA_ECU_2018_RELEASE ('", VA_ECU_2018_RELEASE, "').")
  if (!has07) message("  Ecuador NOTE: base-2007 workbook missing; no years before 2018.")
  if (!has18) message("  Ecuador NOTE: base-2018 pair incomplete (release '", VA_ECU_2018_RELEASE,
                      "'); 14_3 falls back to base 2007 where it has the year.")
  invisible(got)
}

# ---- Peru: INEI, two workbooks per year (365 products x 101 activities) -----
# "cou_<Y>_corrientes_..." (supply-use table: value-added rows) and
# "matrizprod<Y>_corrientes_..." (Make matrix). Revised years carry a suffix
# (_1, _2, ...) that changes with each revision, so the current names are read
# from INEI's index page; the suffix guesses are only the fallback.
PER_INEI_BASE <- Sys.getenv("PER_INEI_BASE", "https://www.inei.gob.pe")
PER_INEI_PAGE <- "/estadisticas/indice-tematico/economia/"
PER_INEI_DIR  <- "/media/MenuRecursivo/indices_tematicos/"

#' Current-price COU / Make workbook names linked on the INEI page:
#' data.table(kind = "COU" | "MPROD", year, name); highest suffix per year.
.per_links <- function(html) {
  rx <- "(cou_|matrizprod)[0-9]{4}_corrientes_365_prod_x_101_activ(_[0-9]+)?\\.xlsx"
  m  <- if (is.null(html)) character(0) else unique(regmatches(html, gregexpr(rx, html))[[1L]])
  if (!length(m)) return(data.table(kind = character(0), year = integer(0), name = character(0)))
  dt <- data.table(
    name = m,
    kind = ifelse(startsWith(m, "cou_"), "COU", "MPROD"),
    year = as.integer(sub("^(cou_|matrizprod)([0-9]{4})_.*$", "\\2", m)),
    rev  = suppressWarnings(as.integer(sub("^.*activ_?([0-9]*)\\.xlsx$", "\\1", m))))
  dt[is.na(rev), rev := 0L]
  dt[order(kind, year, -rev)][, .SD[1L], by = .(kind, year)][, .(kind, year, name)]
}

stage_peru_suts <- function() {
  years <- as.integer(VA_KEEP_YEARS)
  links <- .per_links(.va_fetch_text(paste0(PER_INEI_BASE, PER_INEI_PAGE)))
  if (!nrow(links))
    message("  Peru NOTE: no workbook links found on the INEI page; guessing file names.")
  stem <- c(COU = "cou_%d", MPROD = "matrizprod%d")
  fmt  <- c(COU = VA_PER_COU_FMT, MPROD = VA_PER_MPROD_FMT)
  jobs <- list()
  for (y in years) for (k in names(stem)) {
    nm <- links[kind == k & year == y, name]
    if (!length(nm))
      nm <- paste0(sprintf(stem[[k]], y), "_corrientes_365_prod_x_101_activ",
                   c("_3", "_2", "_1", ""), ".xlsx")
    jobs[[length(jobs) + 1L]] <- list(file = sprintf(fmt[[k]], y),
                                      urls = paste0(PER_INEI_BASE, PER_INEI_DIR, nm))
  }
  got  <- .va_stage_workbooks("PER", VA_PER_SUT_DIR, jobs)
  full <- years[sprintf(VA_PER_COU_FMT, years) %in% got & sprintf(VA_PER_MPROD_FMT, years) %in% got]
  if (!length(full))
    stop("No complete Peru year (COU + Make matrix) could be downloaded. Check PER_INEI_BASE.")
  if (length(setdiff(years, full)))
    message("  Peru NOTE: no complete COU + Make pair for year(s): ",
            paste(setdiff(years, full), collapse = ", "))
  message(sprintf("  Peru: %d complete year(s) staged into %s.", length(full), VA_PER_SUT_DIR))
  invisible(full)
}

# ---- Costa Rica, El Salvador, Nicaragua: ECLAC/CEPAL repository -------------
# The national sites are not scriptable (Costa Rica: undocumented API;
# El Salvador: hashed URLs; Nicaragua: bot wall), so these three, and
# Colombia's DANE workbook, come from
# CEPAL's repository of supply-use tables: a static JSON index plus zip
# archives. The archives are pinned by name in the config (VA_CEPAL_ARCHIVES)
# and unpacked in that order, so a later archive overrides an earlier one for
# the same year. Newer archives in the index are reported, not used.
CEPAL_COU_BASE <- Sys.getenv("CEPAL_COU_BASE", "https://statistics.cepal.org/repository/cou-mip")
CEPAL_FALLBACK_DIR <- c(CRI = "CRI_Costa Rica/COU", SLV = "SLV_El Salvador/COU",
                        NIC = "NIC_Nicaragua/COU", COL = "COL_Colombia/COU")
#' Staging directory of a CEPAL-sourced country.
.cepal_dir <- function(iso3)
  switch(iso3, CRI = VA_CRI_SUT_DIR, SLV = VA_SLV_SUT_DIR, NIC = VA_NIC_SUT_DIR, COL = VA_COL_SUT_DIR)

#' Archive paths ("<folder>/<name>.zip") listed in the repository index.
.cepal_index <- function() {
  js <- .va_fetch_text(paste0(CEPAL_COU_BASE, "/json/json_bd_archivos_zip.json"))
  if (is.null(js)) return(character(0))
  m <- regmatches(js, gregexpr("\"ruta_archivo\"[[:space:]]*:[[:space:]]*\"[^\"]+\"", js))[[1L]]
  gsub("\\\\/", "/", sub("^.*:[[:space:]]*\"([^\"]+)\"$", "\\1", m))
}

#' Copy the workbooks of one downloaded archive into the country's directory
#' under the uniform names. Returns the staged basenames.
.cepal_unpack <- function(zipfile, iso3) {
  dir   <- .cepal_dir(iso3)
  names <- utils::unzip(zipfile, list = TRUE)$Name
  names <- names[grepl("\\.xls[xm]$", names, ignore.case = TRUE) &
                   !grepl("(^|/)(__MACOSX/|~\\$|\\.)", names)]
  if (!length(names)) return(character(0))
  ex <- tempfile("cepal_"); dir.create(ex); on.exit(unlink(ex, recursive = TRUE), add = TRUE)
  utils::unzip(zipfile, files = names, exdir = ex, junkpaths = TRUE)
  src <- file.path(ex, basename(names))
  src <- src[vapply(src, .va_is_workbook, logical(1))]
  va_ensure_dir(dir)
  if (iso3 == "CRI") {
    # one workbook per year; the symmetric input-output tables are not COUs
    src <- src[grepl("^CRI_COU_[0-9]{4}", basename(src))]
    out <- character(0)
    for (p in src) {
      y    <- as.integer(sub("^CRI_COU_([0-9]{4}).*$", "\\1", basename(p)))
      dest <- sprintf(VA_CRI_FILE_FMT, y, tolower(tools::file_ext(p)))
      unlink(file.path(dir, sprintf(VA_CRI_FILE_FMT, y, c("xlsx", "xlsm"))))   # other extension
      file.copy(p, file.path(dir, dest), overwrite = TRUE)
      out <- c(out, dest)
    }
    return(out)
  }
  # Colombia: the archive holds a current-price and a constant-price workbook.
  if (iso3 == "COL") src <- src[grepl("corriente", basename(src), ignore.case = TRUE)]
  if (!length(src)) return(character(0))
  if (length(src) > 1L) {
    src <- src[which.max(file.size(src))]
    message(sprintf("    %s: several workbooks in the archive; using the largest (%s).",
                    iso3, basename(src)))
  }
  dest <- switch(iso3, SLV = VA_SLV_FILE, NIC = VA_NIC_FILE, COL = VA_COL_FILE)
  file.copy(src, file.path(dir, dest), overwrite = TRUE)
  dest
}

stage_cepal_suts <- function(iso3) {
  pinned <- VA_CEPAL_ARCHIVES[[iso3]]
  dir    <- .cepal_dir(iso3)
  index  <- .cepal_index()
  if (!length(index))
    message("  CEPAL NOTE: repository index not readable; using the known folder for ", iso3, ".")
  old_to <- getOption("timeout"); options(timeout = max(600, old_to))
  on.exit(options(timeout = old_to), add = TRUE)
  rows <- list()
  for (a in pinned) {
    ruta <- index[basename(index) == a]
    ruta <- if (length(ruta)) ruta[1L] else file.path(CEPAL_FALLBACK_DIR[[iso3]], a)
    url  <- paste0(CEPAL_COU_BASE, "/Files/", utils::URLencode(ruta))
    tmp  <- tempfile(fileext = ".zip")
    ok <- tryCatch({
      suppressWarnings(utils::download.file(url, tmp, mode = "wb", quiet = TRUE))
      .va_is_workbook(tmp)             # a zip has the same "PK" signature
    }, error = function(e) FALSE)
    got <- if (isTRUE(ok)) tryCatch(.cepal_unpack(tmp, iso3), error = function(e) character(0)) else character(0)
    unlink(tmp)
    if (!length(got)) { message(sprintf("    [%s] not available or holds no COU workbook.", a)); next }
    message(sprintf("    [%s] -> %s", a, paste(got, collapse = ", ")))
    rows[[length(rows) + 1L]] <- cbind(
      rbindlist(lapply(file.path(dir, got), .va_manifest_row, url = url)), archive = a)
  }
  if (!length(rows))
    stop("No CEPAL archive for ", iso3, " could be downloaded. Check CEPAL_COU_BASE and ",
         "VA_CEPAL_ARCHIVES in 00_value_added_config.R.")
  man <- rbindlist(rows)
  man <- man[!duplicated(file, fromLast = TRUE)]     # the later archive is the one on disk
  fwrite(man, .va_manifest_path(dir, iso3))
  # Tell the user when the repository holds something newer than the pin.
  end_year <- function(x) as.integer(sub("^.*_([0-9]{4})\\.zip$", "\\1", x))
  cand  <- basename(index[grepl(sprintf("^%s_COU_[0-9_]+\\.zip$", iso3), basename(index))])
  newer <- setdiff(cand[end_year(cand) > max(end_year(pinned))], VA_CEPAL_IGNORE)
  if (length(newer))
    message(sprintf("  %s NOTE: newer archive(s) in the CEPAL repository, not used: %s. Review and add to VA_CEPAL_ARCHIVES.",
                    iso3, paste(newer, collapse = ", ")))
  invisible(man$file)
}
stage_costarica_suts  <- function() stage_cepal_suts("CRI")
stage_elsalvador_suts <- function() stage_cepal_suts("SLV")
stage_nicaragua_suts  <- function() stage_cepal_suts("NIC")
stage_colombia_suts   <- function() stage_cepal_suts("COL")


# ============================================================================
# DRIVER — run every stage eagerly; report a summary.
# ============================================================================
# Brazil and Canada are REQUIRED by 14_3 (a failure stops the run). OECD and
# Eurostat are OPTIONAL overlays in 14_4, and the national SUT workbooks of
# sections 6 and 7 (Chile, Peru, Ecuador, Guatemala, Dominican Rep., Costa
# Rica, El Salvador, Nicaragua, Colombia) are OPTIONAL sources in 14_3 (a
# failure is reported but does not stop staging the rest; 14_3 then skips that
# country). Each runs regardless of the others' outcome.

message(sprintf("%s\n  Staging value-added network inputs (eager; overwrites) | FABIO years %s\n%s",
                strrep("=", 76),
                paste(range(VA_KEEP_YEARS), collapse = "\u2013"), strrep("=", 76)))

.stages <- list(
  list(name = "Eurostat NAMA", required = FALSE, fn = stage_eurostat_nama),
  list(name = "OECD SUT",      required = FALSE, fn = stage_oecd_sut),
  list(name = "Canada SUTs",   required = TRUE,  fn = stage_canada_suts),
  list(name = "Brazil SUTs",   required = TRUE,  fn = stage_brazil_suts),
  list(name = "Chile SUTs",    required = FALSE, fn = stage_chile_suts,
       skip_note = "optional; 14_3 will skip Chile"),
  list(name = "Peru SUTs",           required = FALSE, fn = stage_peru_suts,
       skip_note = "optional; 14_3 will skip Peru"),
  list(name = "Ecuador SUTs",        required = FALSE, fn = stage_ecuador_suts,
       skip_note = "optional; 14_3 will skip Ecuador"),
  list(name = "Guatemala SUTs",      required = FALSE, fn = stage_guatemala_suts,
       skip_note = "optional; 14_3 will skip Guatemala"),
  list(name = "Dominican Rep. SUTs", required = FALSE, fn = stage_dominicanrep_suts,
       skip_note = "optional; 14_3 will skip the Dominican Republic"),
  list(name = "Costa Rica SUTs",     required = FALSE, fn = stage_costarica_suts,
       skip_note = "optional; 14_3 will skip Costa Rica"),
  list(name = "El Salvador SUTs",    required = FALSE, fn = stage_elsalvador_suts,
       skip_note = "optional; 14_3 will skip El Salvador"),
  list(name = "Nicaragua SUTs",      required = FALSE, fn = stage_nicaragua_suts,
       skip_note = "optional; 14_3 will skip Nicaragua"),
  list(name = "Colombia SUTs",       required = FALSE, fn = stage_colombia_suts,
       skip_note = "optional; 14_3 will skip Colombia")
)

.results <- lapply(.stages, function(s) {
  message(sprintf("\n[ %s ]", s$name))
  err <- tryCatch({ s$fn(); NULL },
                  error = function(e) conditionMessage(e))
  if (!is.null(err))
    message(sprintf("  !! %s FAILED: %s", s$name, err))
  list(name = s$name, required = s$required, ok = is.null(err), err = err,
       skip_note = if (is.null(s$skip_note))
         "optional; 14_4 will skip the overlay" else s$skip_note)
})

message(sprintf("\n%s\n  Staging summary\n%s", strrep("-", 76), strrep("-", 76)))
for (r in .results)
  message(sprintf("  %-20s %s%s", r$name,
                  if (r$ok) "OK" else "FAILED",
                  if (r$required && !r$ok) "  (REQUIRED by 14_3)" else
                    if (!r$required && !r$ok) sprintf("  (%s)", r$skip_note) else ""))

.failed_required <- Filter(function(r) r$required && !r$ok, .results)
if (length(.failed_required))
  stop("Required value-added input(s) failed to stage: ",
       paste(vapply(.failed_required, `[[`, character(1), "name"), collapse = ", "),
       ". 14_3 cannot run without them. See the messages above.")

message("\nDone. 14_3 / 14_4 can now run as pure readers of input/value_added/.")