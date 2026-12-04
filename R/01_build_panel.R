# =====================================================================================
# 01_build_panel.R  --  QSBO panel assembly + run splitting
# Project: State-/time-dependent pricing (Dixon-Grimme 2022 replication for NZ)
#
# Reads the QSBO sector extracts into one long firm x quarter panel, drops sentinel ids,
# standardises the price/cost/demand direction coding, and splits each firm's history into
# "runs" of consecutive, same-District quarters. Runs are the unit within which price spells
# are built (02_spells_hazards.R): the hazard clock never crosses a run boundary, so genuine
# gaps, panel-rotation drop-outs, District changes, and the ~2020 ID-renumbering severance all
# become clean right-censoring / left-truncation rather than spurious long durations.
#
# Pure base R, no package dependencies. Works on the confidential extract in ../data/ and on
# the synthetic fixtures in ../tests/fixtures/ with identical code.
# =====================================================================================

# CompanyID sentinel codes that are not real firms (NZIER padding / non-response markers).
QSBO_SENTINEL_IDS <- c(0L, 9999L, 99999L, 999999L, 9999999L, -1L)

# Direction coding in *_exper columns: 1 = up, 2 = same/no change, 3 = down, 4 = N/A.
QSBO_UP   <- 1L
QSBO_SAME <- 2L
QSBO_DOWN <- 3L
QSBO_NA   <- 4L

# Candidate sub-industry ("type") column names, one per sector file.
.QSBO_TYPE_COLS <- c("Man_type", "Serv_type", "Merc_type_wholesale")

#' Read one QSBO sector CSV into a standardised data.frame.
#'
#' @param path   path to the sector CSV.
#' @param sector short sector label stamped onto every row (e.g. "MB").
#' @return data.frame with columns: sector, CompanyID, Survey, Weight, price, cost, dsales,
#'         District, Region, Employees, subind. Sentinel ids are dropped; price kept as integer code.
read_qsbo_sector <- function(path, sector) {
  d <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
                       encoding = "UTF-8")
  names(d)[1] <- sub("^﻿", "", names(d)[1])   # strip a UTF-8 BOM if present
  req <- c("Survey", "CompanyID", "Ave_price_exper")
  miss <- setdiff(req, names(d))
  if (length(miss)) stop(sprintf("%s: missing required column(s): %s",
                                 basename(path), paste(miss, collapse = ", ")))
  type_col <- intersect(.QSBO_TYPE_COLS, names(d))
  type_col <- if (length(type_col)) type_col[1] else NA_character_

  get <- function(nm) if (nm %in% names(d)) d[[nm]] else NA

  out <- data.frame(
    sector    = sector,
    CompanyID = as.integer(d$CompanyID),
    Survey    = as.integer(d$Survey),
    Weight    = as.numeric(get("Weight")),
    price     = as.integer(d$Ave_price_exper),
    pexp      = as.integer(get("Ave_price_expect")),   # expected selling-price direction
    cost      = as.integer(get("Ave_cost_exper")),
    dsales    = as.integer(get("Dom_sales_exper")),
    District  = as.character(get("District")),
    Region    = as.character(get("Region")),
    Employees = as.integer(get("Employees")),
    subind    = if (!is.na(type_col)) as.character(d[[type_col]]) else NA_character_,
    stringsAsFactors = FALSE
  )
  out <- out[!is.na(out$CompanyID) & out$CompanyID > 0 &
               !(out$CompanyID %in% QSBO_SENTINEL_IDS), , drop = FALSE]
  out <- out[!is.na(out$Survey), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Read and stack all QSBO sector files into one long panel.
#'
#' @param dir   directory holding the sector CSVs.
#' @param files named character vector: names = sector labels, values = file names.
#' @return stacked long panel (see read_qsbo_sector), sorted by sector, CompanyID, Survey.
read_qsbo_panel <- function(dir,
                            files = c(MB        = "MB_2026.csv",
                                      Merchants = "Merchants_2026.csv",
                                      Services  = "Services_2026.csv")) {
  parts <- Map(function(f, s) read_qsbo_sector(file.path(dir, f), s),
               files, names(files))
  panel <- do.call(rbind, parts)
  panel <- panel[order(panel$sector, panel$CompanyID, panel$Survey), , drop = FALSE]
  rownames(panel) <- NULL
  panel
}

#' Split each firm's history into runs of consecutive, same-District quarters.
#'
#' A new run starts whenever the wave gap to the previous observation exceeds one quarter
#' (a genuine gap / drop-out) OR the District changes (the split rule that guards against an
#' id being silently reused for a different firm). The hazard clock is reset at each run start.
#'
#' @param panel            output of read_qsbo_panel (or read_qsbo_sector).
#' @param split_on_district split runs at District changes (default TRUE).
#' @return panel with an added integer `run` column (1-based within each firm) and a
#'         character `firm_run` key = sector:CompanyID:run.
assign_runs <- function(panel, split_on_district = TRUE) {
  panel <- panel[order(panel$sector, panel$CompanyID, panel$Survey), , drop = FALSE]
  # Data-integrity guard: a firm must not have two records in the same wave. A duplicate would
  # make the wave gap 0, split the run at gap zero, and leave the inherited clock order-dependent.
  if (nrow(panel) > 0L) {
    fw <- paste(panel$sector, panel$CompanyID, panel$Survey, sep = ":")
    if (anyDuplicated(fw)) {
      dup <- unique(fw[duplicated(fw)])
      stop(sprintf("assign_runs: %d duplicate firm-wave record(s) (e.g. %s); resolve before run assignment.",
                   length(dup), paste(utils::head(dup, 3L), collapse = ", ")))
    }
  }
  firm <- paste(panel$sector, panel$CompanyID, sep = ":")
  run  <- integer(nrow(panel))
  if (nrow(panel) == 0L) {
    panel$run <- run; panel$firm_run <- character(0); return(panel)
  }
  same_firm  <- c(FALSE, firm[-1] == firm[-length(firm)])
  wave_gap   <- c(NA_integer_, diff(panel$Survey))
  dist_same  <- c(FALSE, panel$District[-1] == panel$District[-nrow(panel)])
  dist_same[is.na(dist_same)] <- FALSE
  r <- 0L
  for (i in seq_len(nrow(panel))) {
    new_run <- !same_firm[i] ||
      is.na(wave_gap[i]) || wave_gap[i] != 1L ||
      (split_on_district && !dist_same[i])
    if (new_run) {
      r <- if (same_firm[i]) r + 1L else 1L
    }
    run[i] <- r
  }
  panel$run <- run
  panel$firm_run <- paste(firm, run, sep = ":")
  panel
}
