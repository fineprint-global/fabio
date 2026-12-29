# ==============================================================================
# National SUT workbook readers — the workbook sources of
# R/14_3_value_added_FABIO_v2_national_SUTs.R
#
#   Brazil, Chile, Peru, Ecuador, Colombia, Guatemala, Costa Rica,
#   Dominican Republic, El Salvador, Nicaragua
#   (Canada is read from StatCan database slices and has its own front half
#   in 14_3.)
#
# Sourced by 14_3 (after its shared front/back-half functions are defined);
# not a pipeline step of its own. It only DEFINES functions and constants.
#
# Each of these countries publishes its supply-use table as Excel workbooks in
# its own layout, staged under uniform names by R/00_09_prep_value_added.R. A
# country-specific READER turns one year's workbook(s) into the canonical long
# tables below; everything after that (cross-checks, Model-B allocation,
# invariant, coverage, leakage diagnostic) is shared in finish_product_va().
#
#   va_ind     activity_code, va_account (LABOUR/CAPITAL/TLS), year, va_value
#   make_long  sut_item_code, activity_code, year, sup_val   (ALL products)
#   va_check   activity_code, year, va_output [, va_total]   (published totals,
#              optional; used only for cross-checks, never for the allocation)
#   note       "<files / sheets>  <layout>" — the layout part is logged
#
# A source plugs into 14_3's COUNTRY_CONFIG with two functions:
#   index(cfg)       data.table, one row per available year (column `year` plus
#                    whatever the reader needs: paths, sheet names, ...)
#   read_year(row)   list(va_ind, make_long, va_check, note) for one index row
# Values are in the unit named by the country's `unit_suffix`. Every
# source is REQUIRED: if nothing is staged, or a reader fails, 14_3's
# run_country() stops (unless the country is switched to optional = TRUE in
# COUNTRY_CONFIG, which skips it with a warning and leaves it on the base).
#
# Product codes carry the classification vintage where a country changed its
# product list (CHL V2008_/V2013_, ECU B2007_/B2018_, CRI R2012_/R2017_,
# DOM R2007_/R2018_), so one concordance file per country covers all years.
#
# Uses from 14_3: VA_ACCOUNTS, make_share_leakage(), write_make_share_leakage().
# ==============================================================================


# ============================================================================
# SHARED PARSING HELPERS
# ============================================================================

#' Collapse internal whitespace and trim — robust label matching (e.g. "Soja  em grão").
norm_label <- function(x) trimws(gsub("[[:space:]]+", " ", as.character(x)))

#' Whole sheet as a character matrix (no header row, every cell as text).
read_sheet_matrix <- function(path, sheet) {
  df <- suppressMessages(readxl::read_excel(
    path, sheet = sheet, col_names = FALSE,
    col_types = "text", .name_repair = "minimal"))
  as.matrix(df)
}

#' Numeric from a text cell (NA on anything non-numeric), silently.
sut_num <- function(v) suppressWarnings(as.numeric(v))

#' Header row = the row (within the first `max_row`) with the most cells
#' matching `regex`; returns its row, the matching columns and their codes.
find_code_header <- function(mat, regex, max_row = 40L, min_n = 10L) {
  rows <- seq_len(min(nrow(mat), max_row))
  cnt  <- vapply(rows, function(r)
    sum(grepl(regex, trimws(as.character(mat[r, ]))), na.rm = TRUE), integer(1))
  r <- which.max(cnt)
  if (!length(r) || cnt[r] < min_n)
    stop("Could not locate a header row with codes like '", regex, "'.")
  cells <- trimws(as.character(mat[r, ]))
  cols  <- which(grepl(regex, cells))
  list(row = as.integer(r), cols = cols, codes = cells[cols])
}

#' Column with the most cells matching `regex` (the product-code column).
find_regex_col <- function(mat, regex, min_n = 10L) {
  cnt <- vapply(seq_len(ncol(mat)), function(j)
    sum(grepl(regex, trimws(as.character(mat[, j]))), na.rm = TRUE), integer(1))
  j <- which.max(cnt)
  if (!length(j) || cnt[j] < min_n)
    stop("Could not locate a column with codes like '", regex, "'.")
  as.integer(j)
}

#' (rows x cols) block of a text matrix -> long Make table, zeros dropped.
block_to_long <- function(mat, rows, cols, row_codes, col_codes, year, factor = 1) {
  vals <- matrix(sut_num(mat[rows, cols, drop = FALSE]), nrow = length(rows))
  long <- data.table(
    sut_item_code = rep(row_codes, times = length(cols)),
    activity_code = rep(col_codes, each  = length(rows)),
    year          = as.integer(year),
    sup_val       = as.vector(vals) * factor)
  long[is.finite(sup_val) & sup_val != 0]
}

#' Row labels: the text of the leading (non-data) columns, collapsed.
lead_labels <- function(mat, lead)
  apply(mat[, lead, drop = FALSE], 1L, function(r)
    norm_label(paste(stats::na.omit(r), collapse = " ")))

#' First row (>= `from`) whose label matches one of `patterns` (tried in
#' order) and that carries numbers in `cols`. Ratio rows ("% ...") never match.
#' Returns NA when absent.
pick_label_row <- function(mat, lab, patterns, cols, from = 1L) {
  ok <- seq_along(lab) >= from & !grepl("^%", lab)
  for (p in patterns) {
    for (r in which(ok & grepl(p, lab, ignore.case = TRUE)))
      if (any(is.finite(sut_num(mat[r, cols])))) return(as.integer(r))
  }
  NA_integer_
}

#' Values of one located row over `cols` (NA -> 0); zeros if the row is absent.
row_values <- function(mat, r, cols) {
  if (is.na(r)) return(numeric(length(cols)))
  v <- sut_num(mat[r, cols]); v[!is.finite(v)] <- 0
  v
}

#' Stack LABOUR / CAPITAL / TLS vectors into the canonical long VA table.
stack_va <- function(codes, year, labour, capital, tls)
  rbindlist(list(
    data.table(activity_code = codes, va_account = "LABOUR",  year = as.integer(year), va_value = labour),
    data.table(activity_code = codes, va_account = "CAPITAL", year = as.integer(year), va_value = capital),
    data.table(activity_code = codes, va_account = "TLS",     year = as.integer(year), va_value = tls)))

#' Title block of a sheet (first rows x cols), lower-cased, one string. The
#' window is generous because some sheets start with empty rows / columns.
sheet_title <- function(path, sheet, rows = 12L, cols = 8L) {
  x <- tryCatch(suppressMessages(readxl::read_excel(
    path, sheet = sheet, range = readxl::cell_limits(c(1, 1), c(rows, cols)),
    col_names = FALSE, col_types = "text", .name_repair = "minimal")),
    error = function(e) NULL)
  if (is.null(x) || !length(x)) return("")
  tolower(paste(stats::na.omit(unlist(x, use.names = FALSE)), collapse = " | "))
}

#' Sheet names with spaces/underscores removed, upper-cased (the statistical
#' offices are not consistent about either).
squash_sheet <- function(x) toupper(gsub("[ _]+", "", x))

#' ASCII, upper-case, underscore-joined key from a product LABEL (used where a
#' table has no product codes). Explicit transliteration so the result is the
#' same on every platform.
label_code <- function(x) {
  x <- chartr("\u00c1\u00c9\u00cd\u00d3\u00da\u00dc\u00d1\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc\u00f1",
              "AEIOUUNaeiouun", as.character(x))
  x <- toupper(gsub("[^A-Za-z0-9]+", "_", x))
  gsub("^_+|_+$", "", x)
}

#' "2010-2012, 2019" from c(2010, 2011, 2012, 2019).
format_year_runs <- function(y) {
  y <- sort(unique(as.integer(y)))
  if (!length(y)) return("")
  run <- cumsum(c(1L, diff(y) != 1L))
  paste(tapply(y, run, function(v)
    if (length(v) > 1L) paste(range(v), collapse = "\u2013") else as.character(v)),
    collapse = ", ")
}
#' One message line per distinct workbook layout instead of one per year.
log_years_by_layout <- function(years, layout) {
  for (l in unique(layout))
    message(sprintf("  [%s] %s", format_year_runs(years[layout == l]), l))
}


# ============================================================================
# GENERIC BUILDER — index + per-year reader in, product VA out
# ============================================================================

#' Make-share allocation (Model B): VA_product = Σ_activities VA_activity ×
#' Make[p,i] / ActivityOutput[i].
allocate_va_make_shares <- function(va_ind, sup_prep, ind_out) {
  shares <- merge(sup_prep, ind_out, by = c("activity_code", "year"))
  shares[, make_share := fifelse(ind_output > 0, sup_val / ind_output, 0)]
  alloc <- merge(va_ind, shares, by = c("activity_code", "year"), allow.cartesian = TRUE)
  alloc[, va_share := va_value * make_share]
  va_prod <- alloc[, .(va_value = sum(va_share, na.rm = TRUE)),
                   by = .(sut_item_code, va_account, year)]
  va_prod[va_value != 0 | va_account %in% VA_ACCOUNTS]
}

#' Shared tail of every generic builder: cross-checks, Model-B allocation,
#' invariant, agri-food coverage, leakage diagnostic.
finish_product_va <- function(cfg, va_ind, make_long, conc_all, use_years,
                              va_check = NULL) {
  message(sprintf("  %d activity x account x year VA rows; accounts: %s.",
                  nrow(va_ind), paste(sort(unique(va_ind$va_account)), collapse = ", ")))
  
  ind_out <- make_long[, .(ind_output = sum(sup_val, na.rm = TRUE)),
                       by = .(activity_code, year)]
  
  # Cross-checks against the totals the workbook itself publishes.
  if (!is.null(va_check) && nrow(va_check) > 0L) {
    cmp <- merge(ind_out, va_check, by = c("activity_code", "year"))
    bad <- cmp[is.finite(va_output) & va_output > 0 &
                 abs(ind_output - va_output) / va_output > 0.01]
    message(sprintf(
      "  Check: Make column sums vs published gross output: %d / %d activity\u00d7year cells differ >1%%.",
      nrow(bad), nrow(cmp)))
    if (nrow(bad) > 0.05 * nrow(cmp))
      warning(sprintf("%s: %d activity\u00d7year cells have a Make column sum >1%% off the published gross output \u2014 check the Make-matrix reader (a total row/column may have been read as data).",
                      cfg$source_name, nrow(bad)), immediate. = TRUE)
    if ("va_total" %in% names(va_check)) {
      vs <- merge(va_ind[, .(va_sum = sum(va_value, na.rm = TRUE)),
                         by = .(activity_code, year)],
                  va_check, by = c("activity_code", "year"))
      badv <- vs[is.finite(va_total) & abs(va_total) > 0 &
                   abs(va_sum - va_total) / abs(va_total) > 0.01]
      message(sprintf(
        "  Check: LABOUR+CAPITAL+TLS vs published value added: %d / %d activity\u00d7year cells differ >1%%  (economy: %.6e vs %.6e).",
        nrow(badv), nrow(vs), vs[, sum(va_sum, na.rm = TRUE)],
        vs[, sum(va_total, na.rm = TRUE)]))
    }
  }
  
  sup_prep <- make_long[sut_item_code %in% conc_all$sut_item_code,
                        .(activity_code, sut_item_code, year, sup_val)]
  
  message("Allocating activity VA to products via Make shares (Model B) ...")
  va_prod_all <- allocate_va_make_shares(va_ind, sup_prep, ind_out)
  message(sprintf("  %d product x account x year VA rows (%d %s products covered).",
                  nrow(va_prod_all), uniqueN(va_prod_all$sut_item_code), cfg$iso3))
  
  # Model-B invariant (allocate to ALL products): sum_p VA_p == sum_i VA_i.
  va_prod_chk <- allocate_va_make_shares(
    va_ind, make_long[, .(activity_code, sut_item_code, year, sup_val)], ind_out)
  tot_act  <- va_ind[,      sum(va_value, na.rm = TRUE)]
  tot_full <- va_prod_chk[, sum(va_value, na.rm = TRUE)]
  message(sprintf(
    "  Model-B invariant (allocate to ALL products): activity \u03a3 = %.6e ; product \u03a3 = %.6e  (%.4f%% diff \u2014 expect ~0).",
    tot_act, tot_full,
    if (tot_act != 0) 100 * (tot_full - tot_act) / abs(tot_act) else NA_real_))
  tot_conc <- va_prod_all[, sum(va_value, na.rm = TRUE)]
  message(sprintf(
    "  Agri-food coverage: concordance products carry %.6e of %.6e total VA (%.1f%% of the economy).",
    tot_conc, tot_act, if (tot_act != 0) 100 * tot_conc / tot_act else NA_real_))
  
  write_make_share_leakage(
    make_share_leakage(va_ind, sup_prep, ind_out, "activity_code"),
    cfg$source_tag, "activity")
  
  # A concordance code that never appears in the Make matrix of a year it
  # should cover is almost always a typo or a classification change.
  conc_years <- unique(make_long[, .(sut_item_code, year)])
  unmatched  <- setdiff(conc_all$sut_item_code, unique(conc_years$sut_item_code))
  if (length(unmatched) > 0L)
    message(sprintf("  %d concordance %s product(s) never appear in the Make matrix: %s",
                    length(unmatched), cfg$iso3, paste(unmatched, collapse = ", ")))
  
  list(va_prod_all = va_prod_all, use_years = use_years)
}
#' Generic builder for index-driven workbook sources. cfg$index(cfg) returns a
#' data.table with one row per available year (column `year` plus whatever the
#' reader needs); cfg$read_year(row) returns list(va_ind, make_long, va_check, note).
build_product_va_workbook <- function(cfg, item_conc_a, item_conc_c, conc_all) {
  if (!requireNamespace("readxl", quietly = TRUE))
    stop("Package 'readxl' is required for the ", cfg$source_name,
         " front half but is not installed.")
  idx <- cfg$index(cfg)
  idx <- idx[year %in% cfg$years][order(year)]
  if (!nrow(idx))
    stop("No ", cfg$source_name, " workbook covering the requested years is staged. ",
         "Run R/00_09_prep_value_added.R first.")
  missing_y <- setdiff(cfg$years, idx$year)
  if (length(missing_y))
    message(sprintf("  Note: %d requested year(s) not available (skipped): %s",
                    length(missing_y), paste(missing_y, collapse = ", ")))
  message(sprintf("Reading %s workbooks (%d year(s): %s) ...", cfg$source_name,
                  nrow(idx), paste(range(idx$year), collapse = "\u2013")))
  parts <- lapply(seq_len(nrow(idx)), function(k) cfg$read_year(idx[k]))
  # A reader's note is "<files / sheets>  <layout>"; log one line per layout.
  log_years_by_layout(idx$year, sub("^.*\\s{2,}", "",
                                    vapply(parts, function(p) p$note, character(1))))
  finish_product_va(
    cfg,
    rbindlist(lapply(parts, `[[`, "va_ind"),    use.names = TRUE),
    rbindlist(lapply(parts, `[[`, "make_long"), use.names = TRUE),
    conc_all, as.integer(idx$year),
    rbindlist(lapply(parts, `[[`, "va_check"),  use.names = TRUE, fill = TRUE))
}

# ============================================================================
# BRAZIL — IBGE TRU workbooks, nivel 68 (68 activities)
# ============================================================================
#
# One pair of .xls files per year in VA_BRA_SUT_DIR:
#   68_tab1_<year>.xls  (Recursos / Supply) → sheet "producao"  (Make matrix)
#   68_tab2_<year>.xls  (Usos    / Use)     → sheet "VA"        (VA by activity)
#
# Accounts (10^6 BRL):
#   LABOUR  = Remunerações
#   CAPITAL = Excedente operacional bruto e rendimento misto bruto
#   TLS     = Outros impostos sobre a produção + Outros subsídios à produção
#             (IBGE stores subsidies NEGATIVE, so both TLS rows are added as-is)
#
# VA_BRA_SUT_DIR and the .xls filename templates are the shared producer/consumer
# contract with R/00_09_prep_value_added.R, so they are defined ONCE in
# R/00_value_added_config.R — do NOT hard-code them here. The sheet names and VA
# labels below are private to this reader.
BRA_SUPPLY_SHEET    <- "producao"            # Make matrix (product x activity)
BRA_USE_SHEET       <- "VA"                  # value-added by activity

# IBGE VA component labels (column A of the "VA" sheet; PARENT rows only).
BRA_LABOUR_LABELS  <- c("Remunera\u00e7\u00f5es")                                  # Remunerações
BRA_CAPITAL_LABELS <- c("Excedente operacional bruto e rendimento misto bruto")
BRA_TLS_POS_LABELS <- c("Outros impostos sobre a produ\u00e7\u00e3o")              # Outros impostos sobre a produção
BRA_TLS_NEG_LABELS <- c("Outros subs\u00eddios \u00e0 produ\u00e7\u00e3o")         # Outros subsídios à produção
# IBGE stores subsidies NEGATIVE → both TLS rows are added as-is (sign +1).
BRA_TLS_SUBSIDY_SIGN <- 1
# Gross-output row label in the "VA" sheet (Make-share denominator cross-check).
BRA_OUTPUT_ROW_LABEL <- "Valor da produ\u00e7\u00e3o"                              # Valor da produção

#' Leading code token of a header cell (text before the first line break, trimmed).
lead_token <- function(x) trimws(sub("[\r\n].*$", "", as.character(x)))

resolve_sheet <- function(path, want) {
  sh  <- readxl::excel_sheets(path)
  hit <- sh[tolower(trimws(sh)) == tolower(trimws(want))]
  if (length(hit) == 0L)
    stop("Workbook ", basename(path), " has no sheet matching '", want,
         "'.  Sheets present: ", paste(sh, collapse = ", "))
  hit[1L]
}

#' Locate the activity HEADER row (most n-digit activity codes); ndigit = 4 for IBGE.
find_activity_header <- function(mat, ndigit = 4L) {
  pat    <- sprintf("^[0-9]{%d}$", ndigit)
  counts <- apply(mat, 1L, function(r) sum(grepl(pat, lead_token(r)), na.rm = TRUE))
  hrow   <- which.max(counts)
  if (length(hrow) == 0L || counts[hrow] < 5L)
    stop("Could not locate the activity header row (expected many ", ndigit,
         "-digit codes in one row).")
  codes <- lead_token(mat[hrow, ])
  cols  <- which(grepl(pat, codes))
  list(row = as.integer(hrow), cols = cols, codes = codes[cols])
}

#' Locate the product-code column (most n-digit product codes); ndigit = 5 for IBGE.
find_code_col <- function(mat, ndigit = 5L) {
  pat    <- sprintf("^[0-9]{%d}$", ndigit)
  counts <- apply(mat, 2L, function(cc) sum(grepl(pat, lead_token(cc)), na.rm = TRUE))
  cc     <- which.max(counts)
  if (length(cc) == 0L || counts[cc] < 5L)
    stop("Could not locate the product-code column (expected many ", ndigit,
         "-digit codes in one column).")
  as.integer(cc)
}

#' Read VA-by-activity from one year's "VA" (Use) workbook → (activity_code,
#' va_account, year, va_value) in 10^6 BRL; attr "output" = gross-output row.
read_bra_va <- function(use_path, year) {
  sheet <- resolve_sheet(use_path, BRA_USE_SHEET)
  mat   <- read_sheet_matrix(use_path, sheet)
  hdr   <- find_activity_header(mat, 4L)
  colA  <- norm_label(mat[, 1L])
  numv  <- function(v) suppressWarnings(as.numeric(v))
  
  acct_spec <- list(
    list(acct = "LABOUR",  labels = BRA_LABOUR_LABELS,  sign = 1),
    list(acct = "CAPITAL", labels = BRA_CAPITAL_LABELS, sign = 1),
    list(acct = "TLS",     labels = BRA_TLS_POS_LABELS, sign = 1),
    list(acct = "TLS",     labels = BRA_TLS_NEG_LABELS, sign = BRA_TLS_SUBSIDY_SIGN))
  
  found  <- character(0); pieces <- list(); subsidy_vals <- numeric(0)
  for (sp in acct_spec) {
    targets <- norm_label(sp$labels)
    rws <- which(colA %in% targets)
    if (length(rws) == 0L) next
    found <- c(found, targets[targets %in% colA[rws]])
    vals  <- numv(mat[rws, hdr$cols, drop = FALSE])
    vals  <- matrix(vals, nrow = length(rws))
    peract <- colSums(vals, na.rm = TRUE) * sp$sign
    if (identical(sp$labels, BRA_TLS_NEG_LABELS)) subsidy_vals <- peract
    pieces[[length(pieces) + 1L]] <- data.table(
      activity_code = hdr$codes, va_account = sp$acct,
      year = as.integer(year), va_value = peract)
  }
  
  expect <- norm_label(c(BRA_LABOUR_LABELS, BRA_CAPITAL_LABELS,
                         BRA_TLS_POS_LABELS, BRA_TLS_NEG_LABELS))
  missing_lab <- setdiff(expect, unique(found))
  if (length(missing_lab) > 0L)
    warning(sprintf("[%d] VA component label(s) NOT found in sheet '%s' ", year, sheet),
            "(check spelling in the config block): ", paste(missing_lab, collapse = " | "))
  
  if (length(subsidy_vals) > 0L && BRA_TLS_SUBSIDY_SIGN == 1 &&
      any(subsidy_vals > 0, na.rm = TRUE))
    warning(sprintf("[%d] 'Outros subsidios a producao' has POSITIVE values after adding ", year),
            "as-is — IBGE usually stores subsidies negative.  If your vintage stores ",
            "them positive, set BRA_TLS_SUBSIDY_SIGN <- -1.")
  
  va_long <- rbindlist(pieces, use.names = TRUE)
  va_long <- va_long[, .(va_value = sum(va_value, na.rm = TRUE)),
                     by = .(activity_code, va_account, year)]
  
  orow <- which(colA %in% norm_label(BRA_OUTPUT_ROW_LABEL))
  if (length(orow) >= 1L) {
    ov <- numv(mat[orow[1L], hdr$cols])
    attr(va_long, "output") <- data.table(
      activity_code = hdr$codes, year = as.integer(year), va_output = ov)
  }
  va_long
}

#' Read the Make matrix from one year's "producao" (Supply) workbook → LONG
#' (sut_item_code, activity_code, year, sup_val) in 10^6 BRL over all products.
read_bra_make <- function(supply_path, year) {
  sheet  <- resolve_sheet(supply_path, BRA_SUPPLY_SHEET)
  mat    <- read_sheet_matrix(supply_path, sheet)
  hdr    <- find_activity_header(mat, 4L)
  pcol   <- find_code_col(mat, 5L)
  codeA  <- lead_token(mat[, pcol])
  codeA  <- ifelse(grepl("^[0-9]{4}$", codeA), paste0("0", codeA), codeA)  # repair lost leading zero
  prows  <- which(grepl("^[0-9]{5}$", codeA))
  numv   <- function(v) suppressWarnings(as.numeric(v))
  
  vals <- numv(mat[prows, hdr$cols, drop = FALSE])
  vals <- matrix(vals, nrow = length(prows),
                 dimnames = list(codeA[prows], hdr$codes))
  long <- as.data.table(as.data.frame(as.table(vals)))
  setnames(long, c("sut_item_code", "activity_code", "sup_val"))
  long[, `:=`(sut_item_code = as.character(sut_item_code),
              activity_code = as.character(activity_code),
              sup_val       = as.numeric(sup_val),
              year          = as.integer(year))]
  long[is.finite(sup_val) & sup_val != 0]
}

#' Years whose supply AND use workbook are both staged: year, supply, use.
index_bra <- function(cfg) {
  y   <- as.integer(cfg$years)
  sup <- file.path(VA_BRA_SUT_DIR, sprintf(VA_BRA_SUPPLY_FILE_FMT, y))
  use <- file.path(VA_BRA_SUT_DIR, sprintf(VA_BRA_USE_FILE_FMT,    y))
  ok  <- file.exists(sup) & file.exists(use)
  data.table(year = y[ok], supply = sup[ok], use = use[ok])
}

#' Read one Brazil year (supply + use workbook).
read_bra_year <- function(row) {
  va_long   <- read_bra_va(row$use, row$year)
  make_long <- read_bra_make(row$supply, row$year)
  list(va_ind    = va_long[, .(activity_code, va_account, year, va_value)],
       make_long = make_long,
       va_check  = attr(va_long, "output"),   # gross-output row; NULL if absent
       note = sprintf("%s + %s  nivel 68, %d activities",
                      basename(row$supply), basename(row$use),
                      uniqueN(va_long$activity_code)))
}


# ============================================================================
# "SNA BLOCK" SOURCES — Guatemala, Costa Rica, Dominican Republic,
#                           El Salvador, Nicaragua
# ============================================================================
#
# These five central banks publish the same SNA-2008 worksheet design:
#
#   supply block   products (rows) x industries (columns), grouped as
#                  P.11 market / P.12 own final use / P.13 non-market, each
#                  followed by a SUBTOTAL column, then "P.1 TOTAL PRODUCCIÓN",
#                  then imports, taxes and margins;
#   use block      the same columns (intermediate consumption), followed by the
#                  value-added rows: B.1b, D.1, D.2/D.29, D.3/D.39, B.2b, B.3b.
#
# Supply and use sit in ONE sheet (stacked) everywhere except Nicaragua (two
# sheets per year, same column layout). The reader anchors on labels, not on
# positions:
#   * the "P.1 TOTAL PRODUCCIÓN" column closes the production columns;
#   * product rows are the rows above the supply "TOTAL" row that carry a
#     number in that column;
#   * SUBTOTAL columns are dropped by header text;
#   * each remaining COLUMN is one allocation unit (an industry within a
#     production type), keyed by its column position — supply and value added
#     share the columns, so no industry-name matching is needed.
# Two arithmetic checks guard the selection, since a subtotal read as data
# would silently distort every make-share:
#   row check     sum of the kept columns == the P.1 total column, per product;
#   column check  sum of the product rows == the supply TOTAL row.
#
# Accounts:
#   LABOUR  = D.1  Remuneración de los asalariados
#   CAPITAL = B.2b Excedente de explotación, bruto + B.3b Ingreso mixto, bruto
#   TLS     = D.29 Otros impuestos sobre la producción − |D.39 Otras
#             subvenciones a la producción|.  Where only D.2 / D.3 are shown
#             (El Salvador, Nicaragua) those are used: taxes on PRODUCTS are not
#             attributed to industries in a use table, so D.2 by industry is D.29.
#             Subsidies are subtracted as an absolute value because the tables
#             disagree on the stored sign.

SNA_P1_TOTAL   <- "p\\.? ?1\\s+total producci"
SNA_USE_TOTAL  <- "total consumo intermedio"
SNA_LAB_LABOUR <- "remuneraci.n de los asalariados"
SNA_LAB_TAX    <- c("otros impuestos sobre la producci",
                    "impuestos sobre la producci.n y las importaciones")
SNA_LAB_SUB    <- c("otras subvenciones a la producci", "subvenciones")
SNA_LAB_EOS    <- "excedente de explotaci.n,? bruto"
SNA_LAB_MIX    <- "ingreso mixto,? bruto"
SNA_LAB_VA     <- "valor agregado bruto"

#' Read one year of an SNA-block table.
#' spec: code_col, data_col, code_regex (NULL = use the label as code),
#'       sub_header_keep (NULL, or a regex the last header row must match),
#'       prefix (function(year) -> product-code prefix for the vintage).
read_sna_block <- function(path, year, supply_sheet, use_sheet, spec) {
  sm  <- read_sheet_matrix(path, supply_sheet)
  top <- seq_len(min(nrow(sm), 30L))
  hit <- which(matrix(grepl(SNA_P1_TOTAL, sm[top, , drop = FALSE], ignore.case = TRUE),
                      nrow = length(top)), arr.ind = TRUE)
  if (!nrow(hit))
    stop(basename(path), " [", supply_sheet, "]: no 'P.1 TOTAL PRODUCCI\u00d3N' column found.")
  p1col <- as.integer(min(hit[, "col"]))
  lead  <- seq_len(spec$data_col - 1L)
  lab   <- lead_labels(sm, lead)
  p1v   <- sut_num(sm[, p1col])
  tot_row <- which(grepl("^total", lab, ignore.case = TRUE) & is.finite(p1v))
  if (!length(tot_row))
    stop(basename(path), " [", supply_sheet, "]: supply TOTAL row not found.")
  tot_row <- tot_row[1L]
  
  raw_code <- trimws(as.character(sm[, spec$code_col])); raw_code[is.na(raw_code)] <- ""
  is_prod  <- seq_len(nrow(sm)) < tot_row & is.finite(p1v) & nzchar(raw_code)
  if (!is.null(spec$code_regex)) is_prod <- is_prod & grepl(spec$code_regex, raw_code)
  prow <- which(is_prod)
  if (length(prow) < 20L)
    stop(basename(path), " [", supply_sheet, "]: only ", length(prow), " product rows found.")
  pcodes <- if (is.null(spec$code_regex)) label_code(raw_code[prow]) else raw_code[prow]
  if (anyDuplicated(pcodes))
    stop(basename(path), " [", supply_sheet, "]: duplicated product code(s): ",
         paste(unique(pcodes[duplicated(pcodes)]), collapse = ", "))
  pcodes <- paste0(spec$prefix(year), pcodes)
  
  # Production columns: data_col .. P.1 total, minus SUBTOTAL (and, for Costa
  # Rica, minus the ownership-split columns that repeat each industry's total).
  hdr_rows <- seq_len(min(prow) - 1L)
  cand     <- spec$data_col:(p1col - 1L)
  hdr_txt  <- apply(sm[hdr_rows, cand, drop = FALSE], 2L, function(cc)
    paste(stats::na.omit(cc), collapse = " "))
  keep <- !grepl("subtotal", hdr_txt, ignore.case = TRUE)
  if (!is.null(spec$sub_header_keep))
    keep <- keep & grepl(spec$sub_header_keep,
                         trimws(as.character(sm[max(hdr_rows), cand])), ignore.case = TRUE)
  vals <- matrix(sut_num(sm[prow, cand, drop = FALSE]), nrow = length(prow))
  keep <- keep & colSums(is.finite(vals)) > 0L
  cols <- cand[keep]; vals <- vals[, keep, drop = FALSE]
  vals0 <- vals; vals0[!is.finite(vals0)] <- 0
  
  tol <- function(a, b) abs(a - b) > 0.005 * pmax(abs(b), 1e-9) & abs(a - b) > 0.5
  row_bad <- sum(tol(rowSums(vals0), p1v[prow]))
  col_bad <- sum(tol(colSums(vals0), row_values(sm, tot_row, cols)))
  if (row_bad > 0L || col_bad > 0L)
    warning(sprintf(
      "%s [%s]: Make-matrix selection check failed (%d product row(s) do not add up to the P.1 total column; %d column(s) do not add up to the TOTAL row). A subtotal may have been read as data.",
      basename(path), supply_sheet, row_bad, col_bad), immediate. = TRUE, call. = FALSE)
  
  ucodes    <- sprintf("C%03d", cols)
  make_long <- block_to_long(sm, prow, cols, pcodes, ucodes, year)
  
  # ── Value-added rows (same columns) ──
  same <- identical(use_sheet, supply_sheet)
  um   <- if (same) sm else read_sheet_matrix(path, use_sheet)
  if (!same) {
    utop <- seq_len(min(nrow(um), 30L))
    if (ncol(um) < p1col ||
        !any(grepl(SNA_USE_TOTAL, um[utop, p1col], ignore.case = TRUE)))
      stop(basename(path), " [", use_sheet, "]: the use sheet's columns do not line up ",
           "with the supply sheet (no 'Total consumo intermedio' in column ", p1col, ").")
  }
  ulab <- if (same) lab else lead_labels(um, lead)
  from <- if (same) tot_row + 1L else 1L
  rr <- function(p) pick_label_row(um, ulab, p, cols, from)
  r_lab <- rr(SNA_LAB_LABOUR); r_tax <- rr(SNA_LAB_TAX); r_sub <- rr(SNA_LAB_SUB)
  r_eos <- rr(SNA_LAB_EOS);    r_mix <- rr(SNA_LAB_MIX); r_va  <- rr(SNA_LAB_VA)
  if (is.na(r_lab) || is.na(r_eos))
    stop(basename(path), " [", use_sheet, "]: value-added rows (D.1 / B.2b) not found.")
  va_ind <- stack_va(
    ucodes, year,
    labour  = row_values(um, r_lab, cols),
    capital = row_values(um, r_eos, cols) + row_values(um, r_mix, cols),
    tls     = row_values(um, r_tax, cols) - abs(row_values(um, r_sub, cols)))
  va_check <- data.table(activity_code = ucodes, year = as.integer(year),
                         va_output = colSums(vals0),
                         va_total  = if (is.na(r_va)) NA_real_ else row_values(um, r_va, cols))
  list(va_ind = va_ind, make_long = make_long, va_check = va_check,
       note = sprintf("%s [%s]  %d products x %d production columns%s%s",
                      basename(path), supply_sheet, length(prow), length(cols),
                      if (is.na(r_tax)) "; NO tax row" else "",
                      if (is.na(r_mix)) "; no mixed-income row" else ""))
}

# ── Per-country specs + year indexes ─────────────────────────────────────────

SNA_SPECS <- list(
  GTM = list(code_col = 2L, data_col = 3L, code_regex = "^P[0-9]{3}$",
             sub_header_keep = NULL, prefix = function(year) ""),
  # Costa Rica: every industry has three columns (Total / two ownership or
  # regime splits); only "Total" is kept. Reference year 2012 (183 products)
  # up to VA_CRI_REF2012_LAST_YEAR, reference year 2017 (184 products) after.
  # The same config constant makes 00_09 stage each year from an archive of
  # the matching reference year, so year and product list cannot disagree.
  CRI = list(code_col = 1L, data_col = 3L, code_regex = "^NP[0-9]{3}$",
             sub_header_keep = "^total$",
             prefix = function(year)
               if (year <= VA_CRI_REF2012_LAST_YEAR) "R2012_" else "R2017_"),
  # Dominican Republic: no product codes; the (transliterated) label is the
  # code. Reference year 2007 for 2007-2017, reference year 2018 from 2018.
  DOM = list(code_col = 1L, data_col = 2L, code_regex = NULL,
             sub_header_keep = NULL,
             prefix = function(year) if (year <= 2017L) "R2007_" else "R2018_"),
  SLV = list(code_col = 1L, data_col = 3L, code_regex = "^[0-9]{2,3}$",
             sub_header_keep = NULL, prefix = function(year) ""),
  NIC = list(code_col = 1L, data_col = 3L, code_regex = "^[0-9]{2,3}$",
             sub_header_keep = NULL, prefix = function(year) "")
)

#' Files in a staged directory matching a pattern (full paths; may be empty).
staged_files <- function(dir, pattern)
  if (dir.exists(dir)) list.files(dir, pattern = pattern, full.names = TRUE) else character(0)

# Guatemala: one workbook; one sheet per year AND valuation. The title block
# names the year; chained-volume sheets are skipped.
index_gtm <- function(cfg) {
  f <- staged_files(VA_GTM_SUT_DIR, paste0("^", VA_GTM_FILE, "$"))
  if (!length(f)) return(data.table(year = integer(0)))
  out <- list()
  for (s in readxl::excel_sheets(f)) {
    ttl <- sheet_title(f, s)
    if (!grepl("oferta y utilizaci", ttl)) next
    if (grepl("encadenad|volumen|a.o anterior|constantes", ttl)) next
    y <- suppressWarnings(as.integer(sub(".*a.o:? *([0-9]{4}).*", "\\1", ttl)))
    if (is.na(y)) next
    out[[length(out) + 1L]] <- data.table(year = y, path = f, supply_sheet = s, use_sheet = s)
  }
  if (!length(out)) return(data.table(year = integer(0)))
  rbindlist(out)[, .SD[1L], by = year]
}

# Costa Rica: one workbook per year, sheet "COU <year>".
index_cri <- function(cfg) {
  f <- staged_files(VA_CRI_SUT_DIR, "^CRI_COU_[0-9]{4}\\.xls[xm]$")
  out <- lapply(f, function(p) {
    y  <- as.integer(sub("^CRI_COU_([0-9]{4})\\..*$", "\\1", basename(p)))
    sh <- readxl::excel_sheets(p)
    s  <- sh[squash_sheet(sh) == sprintf("COU%d", y)]
    if (!length(s)) return(NULL)
    data.table(year = y, path = p, supply_sheet = s[1L], use_sheet = s[1L])
  })
  out <- rbindlist(out)
  if (!nrow(out)) data.table(year = integer(0)) else out[, .SD[1L], by = year]
}

# Dominican Republic / El Salvador: sheets named by year ("2015", "COU_2015").
index_year_sheets <- function(dir, file_pattern, sheet_regex) {
  out <- list()
  for (p in staged_files(dir, file_pattern)) {
    sh  <- readxl::excel_sheets(p)
    hit <- grepl(sheet_regex, trimws(sh))
    if (!any(hit)) next
    out[[length(out) + 1L]] <- data.table(
      year = as.integer(sub(sheet_regex, "\\1", trimws(sh[hit]))),
      path = p, supply_sheet = sh[hit], use_sheet = sh[hit])
  }
  if (!length(out)) return(data.table(year = integer(0)))
  rbindlist(out)[order(year, -xtfrm(path))][, .SD[1L], by = year]
}
index_dom <- function(cfg) index_year_sheets(VA_DOM_SUT_DIR, "^DOM_COU_.*\\.xlsx$", "^([0-9]{4})$")
index_slv <- function(cfg) index_year_sheets(VA_SLV_SUT_DIR, paste0("^", VA_SLV_FILE, "$"), "^COU_([0-9]{4})$")

# Nicaragua: one workbook; numbered sheets, supply and use on separate sheets.
index_nic <- function(cfg) {
  f <- staged_files(VA_NIC_SUT_DIR, paste0("^", VA_NIC_FILE, "$"))
  if (!length(f)) return(data.table(year = integer(0)))
  sup <- list(); use <- list()
  for (s in readxl::excel_sheets(f)) {
    ttl <- sheet_title(f, s)
    if (grepl("matriz de oferta *[0-9]{4}", ttl))
      sup[[length(sup) + 1L]] <- data.table(
        year = as.integer(sub(".*matriz de oferta *([0-9]{4}).*", "\\1", ttl)), supply_sheet = s)
    if (grepl("matriz de utilizaci.n *[0-9]{4}", ttl))
      use[[length(use) + 1L]] <- data.table(
        year = as.integer(sub(".*matriz de utilizaci.n *([0-9]{4}).*", "\\1", ttl)), use_sheet = s)
  }
  if (!length(sup) || !length(use)) return(data.table(year = integer(0)))
  out <- merge(rbindlist(sup), rbindlist(use), by = "year")
  out[, path := f]
  out[, .SD[1L], by = year]
}

#' read_year closure for an SNA-block country.
sna_reader <- function(iso3) function(row)
  read_sna_block(row$path, row$year, row$supply_sheet, row$use_sheet, SNA_SPECS[[iso3]])


# ============================================================================
# CHILE — Banco Central de Chile COU, 111 activities x 176/181 products
# ============================================================================
#
# One workbook per year (VA_CHL_FILE_FMT in VA_CHL_SUT_DIR), 111 activities.
# Two sheets are used, located by their TITLE (the sheet numbers differ between
# benchmarks: Make = sheet "32" / VA = "7" in the 2008 benchmark, "1" / "23"
# from the 2013 benchmark on):
#   "Matriz de producción ... precios básicos"  Make matrix (product x activity)
#   "Cuadrante de valor agregado"               VA components by activity
#
# Product classification — TWO vintages, told apart by the number of product
# rows and written into the product code so one concordance file covers both:
#   V2008_<nnn>  2008 benchmark, 177 product rows   (years <= 2012)
#   V2013_<nnn>  2013 and 2018 benchmarks, 181 rows (identical product lists)
# Activities (111) are the same list in all three benchmarks.
#
# Accounts:
#   LABOUR  = Remuneraciones
#   CAPITAL = Excedente bruto de explotación   (includes mixed income; the bank
#             does not publish mixed income separately at this level)
#   TLS     = Otros impuestos indirectos netos / Otros impuestos netos sobre la
#             producción   (already net of subsidies)
#   Taxes on products ("Impuestos ... sobre bienes y servicios / los productos")
#   are NOT value added of the activity and are left out.
#
# Units: the 2008-benchmark workbooks are in "millones de pesos", later ones in
# "miles de millones de pesos"; both are converted to 10^6 CLP on read.

CHL_MAKE_TITLE  <- "matriz de producci.n"
CHL_VA_TITLE    <- "cuadrante de valor agregado"
CHL_MAKE_SHEETS <- c("1", "32")     # tried first; any other sheet is scanned after
CHL_VA_SHEETS   <- c("23", "7")
CHL_LAB_LABOUR  <- "^remuneraciones"
CHL_LAB_CAPITAL <- "^excedente bruto de explotaci"
CHL_LAB_TLS     <- "^otros impuestos"
CHL_LAB_VA      <- "^valor agregado"
CHL_LAB_OUTPUT  <- "^vbp precio b"

#' Locate the header row holding the running activity numbers 1, 2, ..., n.
#' A data row of small integers/zeros can never satisfy "strictly 1..n", so
#' this is safe on sheets that store explicit zeros.
find_running_header <- function(mat, max_row = 25L, min_n = 20L) {
  for (r in seq_len(min(nrow(mat), max_row))) {
    cells <- trimws(as.character(mat[r, ]))
    cols  <- which(grepl("^[0-9]{1,3}$", cells))
    if (length(cols) < min_n) next
    v <- as.integer(cells[cols])
    if (v[1L] == 1L && all(diff(v) == 1L) && all(diff(cols) == 1L))
      return(list(row = r, cols = cols, codes = sprintf("%03d", v)))
  }
  stop("Could not locate the activity header row (a run 1, 2, ..., n).")
}

#' First row at or just below a label match that actually carries numbers in
#' `cols` (labels in these workbooks are often split over two rows, with the
#' values on the second). Returns NA if the label is absent.
find_value_row <- function(mat, lab, pattern, cols, lookahead = 2L) {
  hit <- which(grepl(pattern, lab, ignore.case = TRUE))
  if (!length(hit)) return(NA_integer_)
  for (r in hit[1L] + 0:lookahead) {
    if (r > nrow(mat)) break
    if (any(is.finite(sut_num(mat[r, cols])))) return(as.integer(r))
  }
  NA_integer_
}

#' Find the sheet whose title block matches `pattern`: preferred names first.
chl_find_sheet <- function(path, pattern, preferred) {
  sh <- readxl::excel_sheets(path)
  for (s in c(intersect(preferred, sh), setdiff(sh, preferred))) {
    ttl <- sheet_title(path, s, rows = 9L, cols = 6L)
    if (grepl(pattern, ttl)) return(list(sheet = s, title = ttl))
  }
  stop("Workbook ", basename(path), " has no sheet titled like '", pattern, "'.")
}

#' Factor taking the sheet's stated unit to 10^6 CLP.
chl_unit_factor <- function(title, path) {
  if (grepl("miles de millones", title)) return(1000)
  if (grepl("millones", title))          return(1)
  stop("Cannot read the monetary unit from the sheet title in ", basename(path),
       " (expected 'millones de pesos' or 'miles de millones de pesos').")
}

#' Read one year's Chile workbook -> list(va_ind, make_long, va_check, note).
read_chile_cou <- function(path, year) {
  # ── Make matrix ──
  ms   <- chl_find_sheet(path, CHL_MAKE_TITLE, CHL_MAKE_SHEETS)
  mfac <- chl_unit_factor(ms$title, path)
  mat  <- read_sheet_matrix(path, ms$sheet)
  hdr  <- find_running_header(mat)
  lead <- seq_len(min(hdr$cols) - 1L)
  below <- seq_len(nrow(mat)) > hdr$row
  is_code <- function(j) below & grepl("^[0-9]{1,3}$", trimws(as.character(mat[, j])))
  pcol  <- lead[which.max(vapply(lead, function(j) sum(is_code(j)), integer(1)))]
  prows <- which(is_code(pcol))
  if (length(prows) < 100L)
    stop("Chile ", year, ": only ", length(prows), " product rows found in sheet '",
         ms$sheet, "' \u2014 unexpected Make-matrix layout.")
  vintage <- if (length(prows) <= 177L) "V2008" else "V2013"
  pcodes  <- sprintf("%s_%03d", vintage, as.integer(trimws(mat[prows, pcol])))
  vals <- matrix(sut_num(mat[prows, hdr$cols, drop = FALSE]), nrow = length(prows))
  make_long <- data.table(
    sut_item_code = rep(pcodes, times = length(hdr$cols)),
    activity_code = rep(hdr$codes, each = length(prows)),
    year          = as.integer(year),
    sup_val       = as.vector(vals) * mfac)
  make_long <- make_long[is.finite(sup_val) & sup_val != 0]
  
  # ── Value-added quadrant ──
  vs   <- chl_find_sheet(path, CHL_VA_TITLE, CHL_VA_SHEETS)
  vfac <- chl_unit_factor(vs$title, path)
  vmat <- read_sheet_matrix(path, vs$sheet)
  vh   <- find_running_header(vmat)
  if (!identical(vh$codes, hdr$codes))
    stop("Chile ", year, ": activity columns of the Make matrix (", length(hdr$codes),
         ") and the value-added quadrant (", length(vh$codes), ") do not match.")
  vlead <- seq_len(min(vh$cols) - 1L)
  lab <- apply(vmat[, vlead, drop = FALSE], 1L, function(r)
    norm_label(paste(stats::na.omit(r), collapse = " ")))
  grab <- function(pattern, what, required = TRUE) {
    r <- find_value_row(vmat, lab, pattern, vh$cols)
    if (is.na(r)) {
      if (required) stop("Chile ", year, ": value-added row '", what,
                         "' not found in sheet '", vs$sheet, "'.")
      return(NULL)
    }
    v <- sut_num(vmat[r, vh$cols]); v[!is.finite(v)] <- 0
    v * vfac
  }
  lab_v <- grab(CHL_LAB_LABOUR,  "Remuneraciones")
  cap_v <- grab(CHL_LAB_CAPITAL, "Excedente bruto de explotaci\u00f3n")
  tls_v <- grab(CHL_LAB_TLS,     "Otros impuestos (netos) sobre la producci\u00f3n")
  va_ind <- rbindlist(list(
    data.table(activity_code = vh$codes, va_account = "LABOUR",  va_value = lab_v),
    data.table(activity_code = vh$codes, va_account = "CAPITAL", va_value = cap_v),
    data.table(activity_code = vh$codes, va_account = "TLS",     va_value = tls_v)))
  va_ind[, year := as.integer(year)]
  setcolorder(va_ind, c("activity_code", "va_account", "year", "va_value"))
  
  out_v <- grab(CHL_LAB_OUTPUT, "VBP precio b\u00e1sico", required = FALSE)
  tot_v <- grab(CHL_LAB_VA,     "Valor agregado",         required = FALSE)
  va_check <- data.table(activity_code = vh$codes, year = as.integer(year),
                         va_output = if (is.null(out_v)) NA_real_ else out_v,
                         va_total  = if (is.null(tot_v)) NA_real_ else tot_v)
  
  list(va_ind = va_ind, make_long = make_long, va_check = va_check,
       note = sprintf("%s  products %s; Make sheet '%s', VA sheet '%s'",
                      basename(path), vintage, ms$sheet, vs$sheet))
}

#' Staged Chile workbooks among the requested years: year, path.
index_chl <- function(cfg) {
  y  <- as.integer(cfg$years)
  p  <- file.path(VA_CHL_SUT_DIR, sprintf(VA_CHL_FILE_FMT, y))
  ok <- file.exists(p)
  data.table(year = y[ok], path = p[ok])
}

read_chl_year <- function(row) read_chile_cou(row$path, row$year)


# ============================================================================
# ECUADOR — Banco Central del Ecuador, two benchmarks
# ============================================================================
#
#   base 2007 (years <= 2017)   one workbook, sheets Of<Y>c (supply, product x
#       industry) and Dm<Y>c (use, with the value-added rows underneath);
#       278 products (9-digit CPCN) x 71 industries (6-digit).
#   base 2018 (years >= 2018)   supply in the TOU workbook (sheets Of_C<yy>,
#       3-digit CPE products x 76 industries, each product on three rows
#       Total / national / imported — "Total" is used); value added by industry
#       in the SEPARATE "Matriz de Empleo e Ingresos" workbook (sheets
#       MEI<Y>), same 76 industry codes.
# 2018-2020 exist under both benchmarks; the 2018 benchmark is used.
# Product codes carry the benchmark: B2007_<9 digits>, B2018_<3 digits>.
#
# Accounts (thousand USD):
#   LABOUR  = Remuneraciones
#   CAPITAL = Excedente bruto de explotación + Ingreso mixto bruto (one
#             combined row in the 2007 base, two rows in the 2018 base)
#   TLS     = Impuestos netos sobre la producción (already net of subsidies)

ECU_FIRST_BASE2018_YEAR <- 2018L
ECU_LAB_LABOUR <- "remuneraciones"
ECU_LAB_TAX    <- "impuestos netos sobre la producci"
ECU_LAB_EOS    <- "excedente bruto de explotaci"
ECU_LAB_MIX    <- "^(.* )?ingreso mixto bruto"
ECU_LAB_VA     <- "valor agregado bruto"
ECU_LAB_OUT    <- "producci.n total"

#' Sheet whose squashed name matches `regex` (first hit), or stop.
ecu_sheet <- function(path, regex, what) {
  sh  <- readxl::excel_sheets(path)
  hit <- sh[grepl(regex, squash_sheet(sh))]
  if (!length(hit)) stop(basename(path), ": no sheet for ", what, ".")
  hit[1L]
}

#' Value-added block of an Ecuador sheet -> list(va_ind, va_check).
ecu_va_block <- function(mat, hdr, year, path, sheet, mixed_separate) {
  lead <- seq_len(min(hdr$cols) - 1L)
  lab  <- lead_labels(mat, lead)
  rr   <- function(p) pick_label_row(mat, lab, p, hdr$cols, from = 1L)
  r_lab <- rr(ECU_LAB_LABOUR); r_tax <- rr(ECU_LAB_TAX); r_eos <- rr(ECU_LAB_EOS)
  r_mix <- if (mixed_separate) rr(ECU_LAB_MIX) else NA_integer_
  if (is.na(r_lab) || is.na(r_eos) || (mixed_separate && is.na(r_mix)))
    stop(basename(path), " [", sheet, "]: value-added rows not found.")
  list(
    va_ind = stack_va(
      hdr$codes, year,
      labour  = row_values(mat, r_lab, hdr$cols),
      capital = row_values(mat, r_eos, hdr$cols) + row_values(mat, r_mix, hdr$cols),
      tls     = row_values(mat, r_tax, hdr$cols)),
    va_check = data.table(
      activity_code = hdr$codes, year = as.integer(year),
      va_output = { r <- rr(ECU_LAB_OUT); if (is.na(r)) NA_real_ else row_values(mat, r, hdr$cols) },
      va_total  = { r <- rr(ECU_LAB_VA);  if (is.na(r)) NA_real_ else row_values(mat, r, hdr$cols) }))
}

read_ecu_base2007 <- function(path, year) {
  yy  <- year %% 100L
  ofs <- ecu_sheet(path, sprintf("^OF(20)?%02dC$", yy), paste("supply", year))
  dms <- ecu_sheet(path, sprintf("^DM(20)?%02dC$", yy), paste("use", year))
  om  <- read_sheet_matrix(path, ofs)
  hdr <- find_code_header(om, "^[0-9]{6}$", max_row = 10L)
  pcol  <- find_regex_col(om, "^[0-9]{9}$")
  prow  <- which(grepl("^[0-9]{9}$", trimws(as.character(om[, pcol]))))
  make_long <- block_to_long(om, prow, hdr$cols,
                             paste0("B2007_", trimws(om[prow, pcol])), hdr$codes, year)
  dm   <- read_sheet_matrix(path, dms)
  dhdr <- find_code_header(dm, "^[0-9]{6}$", max_row = 10L)
  if (!setequal(dhdr$codes, hdr$codes))
    stop(basename(path), ": industries of ", ofs, " and ", dms, " differ.")
  va <- ecu_va_block(dm, dhdr, year, path, dms, mixed_separate = FALSE)
  c(va, list(make_long = make_long,
             note = sprintf("%s [%s + %s]  base 2007, %d products x %d industries",
                            basename(path), trimws(ofs), trimws(dms), length(prow), length(hdr$cols))))
}

read_ecu_base2018 <- function(tou_path, mei_path, year) {
  yy  <- year %% 100L
  ofs <- ecu_sheet(tou_path, sprintf("^OF(C%02d|%dC)P?$", yy, year), paste("supply", year))
  mes <- ecu_sheet(mei_path, sprintf("^MEI%dP?$", year), paste("value added", year))
  om  <- read_sheet_matrix(tou_path, ofs)
  hdr <- find_code_header(om, "^[0-9]{2}$", max_row = 6L, min_n = 30L)
  below <- om[hdr$row + 1L, ]
  ccol  <- which(grepl("^componente$", trimws(below), ignore.case = TRUE))
  pcol  <- which(grepl("^cpe$",        trimws(below), ignore.case = TRUE))
  if (length(ccol) != 1L || length(pcol) != 1L)
    stop(basename(tou_path), " [", ofs, "]: 'CPE' / 'Componente' columns not found.")
  prow <- which(grepl("^[0-9]{3}$", trimws(as.character(om[, pcol]))) &
                  grepl("^total$", trimws(as.character(om[, ccol])), ignore.case = TRUE))
  make_long <- block_to_long(om, prow, hdr$cols,
                             paste0("B2018_", trimws(om[prow, pcol])), hdr$codes, year)
  mm   <- read_sheet_matrix(mei_path, mes)
  mhdr <- find_code_header(mm, "^[0-9]{2}$", max_row = 6L, min_n = 30L)
  if (!setequal(mhdr$codes, hdr$codes))
    stop("Ecuador ", year, ": industries of the supply table and the MEI differ.")
  va <- ecu_va_block(mm, mhdr, year, mei_path, mes, mixed_separate = TRUE)
  c(va, list(make_long = make_long,
             note = sprintf("%s [%s] + %s [%s]  base 2018, %d products x %d industries",
                            basename(tou_path), trimws(ofs), basename(mei_path), mes,
                            length(prow), length(hdr$cols))))
}

index_ecu <- function(cfg) {
  f07 <- file.path(VA_ECU_SUT_DIR, VA_ECU_TOU2007_FILE)
  f18 <- file.path(VA_ECU_SUT_DIR, VA_ECU_TOU2018_FILE)
  mei <- file.path(VA_ECU_SUT_DIR, VA_ECU_MEI2018_FILE)
  out <- list()
  if (file.exists(f18) && file.exists(mei)) {
    sh <- squash_sheet(readxl::excel_sheets(mei))
    y  <- as.integer(sub("^MEI([0-9]{4})P?$", "\\1", sh[grepl("^MEI[0-9]{4}P?$", sh)]))
    if (length(y)) out[[1L]] <- data.table(year = y, base = 2018L, path = f18, mei = mei)
  }
  if (file.exists(f07)) {
    sh <- squash_sheet(readxl::excel_sheets(f07))
    yy <- sub("^OF(20)?([0-9]{2})C$", "\\2", sh[grepl("^OF(20)?[0-9]{2}C$", sh)])
    y  <- 2000L + as.integer(yy)
    y  <- y[y < ECU_FIRST_BASE2018_YEAR | !length(out)]
    if (length(y)) out[[length(out) + 1L]] <-
      data.table(year = y, base = 2007L, path = f07, mei = NA_character_)
  }
  if (!length(out)) return(data.table(year = integer(0)))
  rbindlist(out)[order(year, -base)][, .SD[1L], by = year]
}

read_ecu_year <- function(row)
  if (row$base == 2018L) read_ecu_base2018(row$path, row$mei, row$year) else
    read_ecu_base2007(row$path, row$year)


# ============================================================================
# PERU — INEI, 365 products x 101 activities (base 2007)
# ============================================================================
#
# Two workbooks per year:
#   PER_MPROD_<Y>.xlsx  "Matriz de Producción": the Make matrix (product x
#                       activity, including secondary production);
#   PER_COU_<Y>.xlsx    the supply-use table; only its value-added rows are
#                       used, located by INEI's row codes.
# Accounts (million soles):
#   LABOUR  = 0D1    Remuneración de los asalariados
#   CAPITAL = B0A001 Excedente bruto de explotación + B0A002 Ingreso mixto
#   TLS     = 0D200E Otros impuestos sobre la producción
#             − |0D3009 Otras subvenciones a la producción|
# Agriculture has only four activities (crops, livestock, forestry/hunting,
# agricultural services) — the detail is on the product side.

PER_ROWS <- c(labour = "0D1", tax = "0D200E", sub = "0D3009",
              eos = "B0A001", mix = "B0A002", va = "B01", out = "0P1")

read_peru_year <- function(row) {
  mm   <- read_sheet_matrix(row$mprod, readxl::excel_sheets(row$mprod)[1L])
  hdr  <- find_code_header(mm, "^[0-9]{6}$")
  pcol <- find_regex_col(mm, "^[0-9]{9}$")
  prow <- which(grepl("^[0-9]{9}$", trimws(as.character(mm[, pcol]))))
  make_long <- block_to_long(mm, prow, hdr$cols, trimws(mm[prow, pcol]), hdr$codes, row$year)
  
  cm   <- read_sheet_matrix(row$cou, readxl::excel_sheets(row$cou)[1L])
  chdr <- find_code_header(cm, "^[0-9]{6}$")
  if (!setequal(chdr$codes, hdr$codes))
    stop("Peru ", row$year, ": activities of the Make matrix and the COU differ.")
  lead <- seq_len(min(chdr$cols) - 1L)
  code_row <- function(code) {
    hit <- which(matrix(trimws(as.character(cm[, lead])) == code, nrow = nrow(cm)), arr.ind = TRUE)
    if (!nrow(hit)) NA_integer_ else as.integer(hit[1L, "row"])
  }
  r <- vapply(PER_ROWS, code_row, integer(1))
  if (is.na(r[["labour"]]) || is.na(r[["eos"]]))
    stop("Peru ", row$year, ": value-added rows (0D1 / B0A001) not found in ", basename(row$cou), ".")
  v <- function(k) row_values(cm, r[[k]], chdr$cols)
  list(
    va_ind = stack_va(chdr$codes, row$year, labour = v("labour"),
                      capital = v("eos") + v("mix"), tls = v("tax") - abs(v("sub"))),
    make_long = make_long,
    va_check  = data.table(activity_code = chdr$codes, year = as.integer(row$year),
                           va_output = v("out"), va_total = v("va")),
    note = sprintf("%s + %s  %d products x %d activities",
                   basename(row$mprod), basename(row$cou), length(prow), length(hdr$cols)))
}

index_per <- function(cfg) {
  y  <- as.integer(cfg$years)
  mp <- file.path(VA_PER_SUT_DIR, sprintf(VA_PER_MPROD_FMT, y))
  co <- file.path(VA_PER_SUT_DIR, sprintf(VA_PER_COU_FMT,   y))
  ok <- file.exists(mp) & file.exists(co)
  data.table(year = y[ok], mprod = mp[ok], cou = co[ok])
}


# ============================================================================
# COLOMBIA — DANE supply-use tables, base 2015, six-digit products
# ============================================================================
#
# One workbook (VA_COL_FILE), current prices, all years 2014 onwards. Each year
# has FOUR sheets: supply and use at two digits (61 products) and at six digits
# (394 products). Only the six-digit pair is used; the workbook's "Índice"
# sheet says which "Cuadro <n>" sheet is which (some sheets do not state their
# year, so the index is the only reliable key).
#
#   supply sheet   products (6-digit CPC, rows) x 61 activities (columns), then
#                  a "Total" column; the "Total" row closes the product rows.
#   use sheet      intermediate consumption by the same 61 activities in the
#                  same order (the columns carry no activity codes), then,
#                  below the "Total" row: Total producción, Valor agregado,
#                  Remuneración de los asalariados, Otros impuestos sobre la
#                  producción, Otras subvenciones a la producción, Ingreso
#                  mixto, Excedente de explotación bruto.
# The use sheet's activity columns are located by its "Total producción" row
# and must reproduce the supply sheet's column totals (checked below), so a
# shifted or re-ordered layout stops the year instead of mis-assigning VA.
# Unit: miles de millones de pesos = 10^9 COP. Years before 2014 exist only at
# 61 products (9 agri-food) on the previous base and are not used.

COL_PRODUCT_REGEX <- "^[0-9]{6}$"

#' Year index from the workbook's "Índice" sheet: year, supply_sheet, use_sheet.
index_col <- function(cfg) {
  f <- file.path(VA_COL_SUT_DIR, VA_COL_FILE)
  if (!file.exists(f)) return(data.table(year = integer(0)))
  sh  <- readxl::excel_sheets(f)
  idx <- sh[grepl("^.ndice$", trimws(sh), ignore.case = TRUE)]
  if (!length(idx))
    stop(basename(f), ": no '\u00cdndice' sheet; cannot tell the six-digit sheets apart.")
  m   <- read_sheet_matrix(f, idx[1L])
  txt <- apply(m, 1L, function(r) norm_label(paste(stats::na.omit(r), collapse = " | ")))
  squash <- function(x) tolower(gsub("\\s+", " ", trimws(x)))
  out <- list()
  for (i in which(grepl("oferta.?utilizaci.n +[0-9]{4}.*seis d.gitos", txt, ignore.case = TRUE))) {
    y   <- as.integer(sub("^.*oferta.?utilizaci.n +([0-9]{4}).*$", "\\1", txt[i],
                          ignore.case = TRUE))
    nxt <- txt[i + seq_len(min(3L, length(txt) - i))]
    # Sheet named "Cuadro <n>" on the first of the next rows matching `p`.
    pick <- function(p) {
      h <- nxt[grepl(p, nxt, ignore.case = TRUE)]
      if (!length(h)) return(NA_character_)
      nm  <- trimws(sub("^.*(cuadro +[0-9]+).*$", "\\1", h[1L], ignore.case = TRUE))
      hit <- sh[squash(sh) == squash(nm)]
      if (length(hit)) hit[1L] else NA_character_
    }
    s <- pick("cuadro +[0-9]+.*cuadro oferta")
    u <- pick("cuadro +[0-9]+.*cuadro utilizaci")
    if (is.na(y) || is.na(s) || is.na(u)) next
    out[[length(out) + 1L]] <- data.table(year = y, path = f, supply_sheet = s, use_sheet = u)
  }
  if (!length(out)) return(data.table(year = integer(0)))
  rbindlist(out)[, .SD[1L], by = year]
}

#' Read one Colombia year (six-digit supply + use sheets).
read_col_year <- function(row) {
  tag <- function(s) sprintf("%s [%s]", basename(row$path), s)
  # Whole numbers in 10^9 COP: allow for rounding of the published totals.
  off <- function(a, b) abs(a - b) > pmax(0.005 * abs(b), 3)
  
  # ── Supply sheet: Make matrix ──
  sm   <- read_sheet_matrix(row$path, row$supply_sheet)
  code <- trimws(as.character(sm[, 1L]))
  code[is.na(code)] <- ""
  lab2 <- norm_label(as.character(sm[, 2L]))
  lab2[is.na(lab2)] <- ""
  tot_row <- which(grepl("^total$", lab2, ignore.case = TRUE))
  if (!length(tot_row))
    stop(tag(row$supply_sheet), ": supply 'Total' row not found.")
  tot_row <- tot_row[1L]
  prow <- which(grepl(COL_PRODUCT_REGEX, code) & seq_along(code) < tot_row)
  if (length(prow) < 300L)
    stop(tag(row$supply_sheet), ": only ", length(prow),
         " six-digit product rows (is this the two-digit sheet?).")
  if (anyDuplicated(code[prow]))
    stop(tag(row$supply_sheet), ": duplicated product code(s).")
  
  # Activity columns: the header row above the products with the most filled
  # cells; they run from the first filled cell after the eight supply-total
  # columns up to the "Total" column.
  hdr  <- seq_len(min(prow) - 1L)
  cnt  <- vapply(hdr, function(r) sum(!is.na(sm[r, ])), integer(1))
  hc   <- trimws(as.character(sm[hdr[which.max(cnt)], ]))
  tcol <- which(grepl("^total$", hc, ignore.case = TRUE))
  if (!length(tcol))
    stop(tag(row$supply_sheet), ": no 'Total' column in the activity header row.")
  tcol <- tcol[1L]
  cols <- which(!is.na(hc) & nzchar(hc) & seq_along(hc) < tcol)
  if (length(cols) < 40L || any(diff(cols) != 1L))
    stop(tag(row$supply_sheet), ": activity columns are not one contiguous block (",
         length(cols), " found).")
  vals <- matrix(sut_num(sm[prow, cols, drop = FALSE]), nrow = length(prow))
  vals[!is.finite(vals)] <- 0
  row_tot <- sut_num(sm[prow, tcol])
  row_tot[!is.finite(row_tot)] <- 0
  row_bad <- sum(off(rowSums(vals), row_tot))
  col_bad <- sum(off(colSums(vals), row_values(sm, tot_row, cols)))
  if (row_bad > 0L || col_bad > 0L)
    warning(sprintf(
      "%s: Make-matrix selection check failed (%d product row(s) do not add up to the Total column; %d column(s) do not add up to the Total row).",
      tag(row$supply_sheet), row_bad, col_bad), immediate. = TRUE, call. = FALSE)
  ucodes    <- sprintf("A%02d", seq_along(cols))
  make_long <- block_to_long(sm, prow, cols, code[prow], ucodes, row$year)
  
  # ── Use sheet: same activities, same order ──
  um   <- read_sheet_matrix(row$path, row$use_sheet)
  ulab <- norm_label(as.character(um[, 2L]))
  ulab[is.na(ulab)] <- ""
  utot <- which(grepl("^total$", ulab, ignore.case = TRUE))
  if (!length(utot))
    stop(tag(row$use_sheet), ": use 'Total' row not found.")
  from  <- utot[1L] + 1L
  r_out <- which(grepl("^total producci", ulab, ignore.case = TRUE) & seq_along(ulab) >= from)
  if (!length(r_out))
    stop(tag(row$use_sheet), ": 'Total producci\u00f3n' row not found.")
  r_out  <- r_out[1L]
  filled <- which(is.finite(sut_num(um[r_out, ])))
  if (!length(filled))
    stop(tag(row$use_sheet), ": 'Total producci\u00f3n' row is empty.")
  ucols <- filled[1L] + seq_along(cols) - 1L
  if (max(ucols) > ncol(um))
    stop(tag(row$use_sheet), ": fewer activity columns than the supply sheet.")
  out_use <- row_values(um, r_out, ucols)
  mis     <- sum(off(out_use, colSums(vals)))
  if (mis > 0.05 * length(cols))
    stop(tag(row$use_sheet), ": the use sheet's activity columns do not line up with the ",
         "supply sheet (", mis, " of ", length(cols), " output totals differ).")
  
  rr    <- function(p) pick_label_row(um, ulab, p, ucols, from)
  r_lab <- rr("^remuneraci.n de los asalariados")
  r_tax <- rr("^otros impuestos sobre la producci")
  r_sub <- rr("^otras subvenciones a la producci")
  r_mix <- rr("^ingreso mixto")
  r_eos <- rr("^excedente de explotaci")
  r_va  <- rr("^valor agregado")
  if (is.na(r_lab) || is.na(r_eos))
    stop(tag(row$use_sheet), ": value-added rows (remuneraci\u00f3n / excedente) not found.")
  va_ind <- stack_va(
    ucodes, row$year,
    labour  = row_values(um, r_lab, ucols),
    capital = row_values(um, r_eos, ucols) + row_values(um, r_mix, ucols),
    tls     = row_values(um, r_tax, ucols) - abs(row_values(um, r_sub, ucols)))
  va_check <- data.table(
    activity_code = ucodes, year = as.integer(row$year),
    va_output = out_use,
    va_total  = if (is.na(r_va)) NA_real_ else row_values(um, r_va, ucols))
  list(va_ind = va_ind, make_long = make_long, va_check = va_check,
       note = sprintf("%s [%s / %s]  %d products x %d activities%s",
                      basename(row$path), row$supply_sheet, row$use_sheet,
                      length(prow), length(cols), if (is.na(r_tax)) "; NO tax row" else ""))
}
