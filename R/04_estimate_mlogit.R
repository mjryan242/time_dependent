# =====================================================================================
# 04_estimate_mlogit.R  --  Dixon-Grimme multinomial logit: the four specifications
# Project: State-/time-dependent pricing (Dixon-Grimme 2022 replication for NZ)
#
# Estimates the DG model of the three-way price outcome (up / no change=base / down) on the
# design matrix from 03_state_macro_vars.R, in the four nested specifications DG report:
#
#   S1  Agg            macro only
#   S2  Agg + Haz      + the time-dependence (hazard) block
#   S3  Agg + Micro    + firm state, NO hazards
#   S4  Agg + Haz + Micro   full model
#
# Fitting is nnet::multinom (ships with R; base outcome = "same" via outcome_f). Inference on
# firm-clustered standard errors uses a FIRM cluster bootstrap (resample firms with replacement),
# which is the dependency-free analogue of DG's cluster-robust SEs and respects the within-firm
# correlation of repeated price decisions. Average marginal effects are computed by finite
# differences on predicted probabilities (no marginaleffects package needed). An ordered-probit
# robustness hook (oglmx) is provided but optional.
#
# Count R2 / Change Count R2 -- the DG device for attributing predictability to the Agg/Haz/Micro
# blocks -- is included here as a fit statistic so the four specifications can be compared; the
# full block-by-block decomposition belongs in 05_decomposition.R.
#
# Depends on 01-03 and nnet. data.table not required.
# =====================================================================================

#' Build a model formula from named variable blocks.
#' @param blocks list with elements Agg/Haz/Micro (from dg_var_blocks()).
#' @param which  which blocks to include.
#' @param response response variable name (default the releveled factor outcome_f).
dg_formula <- function(blocks, which = c("Agg", "Haz", "Micro"), response = "outcome_f") {
  terms <- unlist(blocks[which], use.names = FALSE)
  terms <- terms[!is.na(terms) & nzchar(terms)]
  if (length(terms) == 0L) return(stats::reformulate("1", response = response))  # constant only
  stats::reformulate(terms, response = response)
}

#' The four DG specifications as formulas.
dg_spec_formulas <- function(blocks, response = "outcome_f") {
  list(
    S1_Agg        = dg_formula(blocks, "Agg", response),
    S2_Agg_Haz    = dg_formula(blocks, c("Agg", "Haz"), response),
    S3_Agg_Micro  = dg_formula(blocks, c("Agg", "Micro"), response),
    S4_Full       = dg_formula(blocks, c("Agg", "Haz", "Micro"), response)
  )
}

#' Fit one multinomial logit. Drops rows with NA in the model variables and stashes the data used.
#'
#' @param cluster the firm-identity column for clustered inference. Default "firm"
#'   (sector:CompanyID), the whole-firm key, because a bare CompanyID can collide across sectors and
#'   firm_run would split one firm into independent clusters. Falls back to "CompanyID" if "firm" is
#'   absent. `attr(fit, "converged")` records whether multinom reached convergence.
fit_mlogit <- function(data, formula, cluster = "firm", maxit = 500L, trace = FALSE) {
  if (!requireNamespace("nnet", quietly = TRUE)) stop("package 'nnet' is required")
  if (!cluster %in% names(data) && "CompanyID" %in% names(data)) cluster <- "CompanyID"
  vars <- all.vars(formula)
  keep <- intersect(unique(c(vars, cluster, "sector", "Survey")), names(data))
  d <- data[, keep, drop = FALSE]
  d <- d[stats::complete.cases(d[, vars, drop = FALSE]), , drop = FALSE]
  if (nrow(d) == 0L) stop("no complete cases for this formula")
  fit <- nnet::multinom(formula, data = d, maxit = maxit, trace = trace)
  attr(fit, "model_data") <- d
  attr(fit, "cluster")    <- cluster
  attr(fit, "formula")    <- formula
  attr(fit, "converged")  <- isTRUE(fit$convergence == 0L)
  fit
}

#' Flatten a multinom coefficient matrix to a named vector "<equation>:<term>".
flat_coef <- function(fit) {
  cf <- stats::coef(fit)
  if (is.null(dim(cf))) return(cf)                      # binary outcome edge case
  out <- numeric(0)
  for (i in seq_len(nrow(cf))) {
    vi <- cf[i, ]; names(vi) <- paste(rownames(cf)[i], colnames(cf), sep = ":")
    out <- c(out, vi)
  }
  out
}

#' Firm cluster bootstrap standard errors for a fitted multinom.
#'
#' Resamples whole firms (clusters) with replacement B times, refits, and takes the SD of each
#' coefficient across replicates. Replicates that drop a term (e.g. an unobserved duration level)
#' are aligned by name; missing entries are ignored in the SD.
#'
#' @return data.frame: term, estimate, se, z, p (two-sided normal).
cluster_bootstrap_se <- function(fit, B = 200L, seed = 1L) {
  d <- attr(fit, "model_data"); cl <- attr(fit, "cluster"); fo <- attr(fit, "formula")
  if (is.null(d) || is.null(cl)) stop("fit must come from fit_mlogit()")
  est <- flat_coef(fit); master <- names(est)
  ids <- unique(d[[cl]])
  if (length(ids) < 2L) {
    warning("cluster_bootstrap_se: fewer than 2 clusters; returning NA standard errors.")
    return(data.frame(term = master, estimate = est, se = NA_real_, z = NA_real_,
                      p = NA_real_, row.names = NULL))
  }
  set.seed(seed)
  reps <- matrix(NA_real_, nrow = B, ncol = length(master), dimnames = list(NULL, master))
  for (b in seq_len(B)) {
    # sample.int avoids sample()'s "single value n -> 1:n" shorthand when ids has length 1 or is numeric
    samp <- ids[sample.int(length(ids), length(ids), replace = TRUE)]
    rows <- unlist(lapply(samp, function(i) which(d[[cl]] == i)), use.names = FALSE)
    db <- d[rows, , drop = FALSE]
    fb <- tryCatch(nnet::multinom(fo, data = db, maxit = 500L, trace = FALSE),
                   error = function(e) NULL)
    if (is.null(fb)) next
    fc <- flat_coef(fb)
    common <- intersect(names(fc), master)
    reps[b, common] <- fc[common]
  }
  se <- apply(reps, 2, function(x) stats::sd(x, na.rm = TRUE))
  z  <- est / se
  data.frame(term = master, estimate = est, se = se, z = z,
             p = 2 * stats::pnorm(-abs(z)), row.names = NULL)
}

#' Average marginal effect of one Micro/Agg variable on each outcome probability.
#'
#' Dummy variables (values in {0,1}): discrete change 0 -> 1. Continuous: central finite difference.
#' @return named matrix [outcome x 1] of average marginal effects.
avg_marginal_effect <- function(fit, var, h = NULL) {
  d <- attr(fit, "model_data")
  if (!var %in% names(d)) stop(sprintf("'%s' not in model data", var))
  x <- d[[var]]
  if (is.factor(x) || is.character(x))
    stop(sprintf("avg_marginal_effect does not support the categorical variable '%s' ",
                 var), "(e.g. the hazard factor); use hazard_profile() for duration effects.")
  is_dummy <- is.numeric(x) && all(x[!is.na(x)] %in% c(0, 1))
  if (is_dummy) {
    # Move from the base "no change" state (both direction dummies 0) to this direction = 1,
    # holding the OPPOSITE-direction dummy at 0 so the counterfactual stays a feasible state.
    opp <- if (grepl("_up$", var)) sub("_up$", "_dn", var)
           else if (grepl("_dn$", var)) sub("_dn$", "_up", var) else NA_character_
    d0 <- d; d0[[var]] <- 0; d1 <- d; d1[[var]] <- 1
    if (!is.na(opp) && opp %in% names(d)) { d0[[opp]] <- 0; d1[[opp]] <- 0 }
    p1 <- stats::predict(fit, newdata = d1, type = "probs")
    p0 <- stats::predict(fit, newdata = d0, type = "probs")
    ame <- colMeans(p1 - p0)
  } else {
    if (is.null(h)) h <- stats::sd(x, na.rm = TRUE) * 0.01 + 1e-6
    dp <- d; dp[[var]] <- x + h; dm <- d; dm[[var]] <- x - h
    pp <- stats::predict(fit, newdata = dp, type = "probs")
    pm <- stats::predict(fit, newdata = dm, type = "probs")
    ame <- colMeans((pp - pm) / (2 * h))
  }
  matrix(ame, ncol = 1, dimnames = list(names(ame), var))
}

#' Count R2, Adjusted Count R2 and Change Count R2 for a fitted multinom.
#'
#' Predicted outcome = argmax predicted probability.
#'   count_r2        = share of all rows predicted correctly (DG "Count R2", Table 4).
#'   adj_count_r2    = DG "Adjusted Count R2" = (N_correct - N_mode) / (N - N_mode), where N_mode is
#'                     the count of the most frequent ACTUAL category (here almost always "no
#'                     change"). This is the share correctly predicted BEYOND the naive rule of always
#'                     predicting the mode, so it is ~0 for a model that only ever predicts no-change
#'                     and rises as the Haz/Micro blocks let the model call actual changes. It is the
#'                     measure the DG decomposition (Table 4) attributes across blocks, and is the
#'                     default metric in 05_decomposition.R. Can be negative (worse than the mode).
#'   change_count_r2 = share of ACTUAL changes (up or down) predicted as the right change -- a
#'                     "changes-only" diagnostic, retained alongside the DG measure.
#' @return list(count_r2, adj_count_r2, change_count_r2, up_r2, down_r2, n).
count_r2 <- function(fit) {
  d <- attr(fit, "model_data")
  probs <- stats::predict(fit, newdata = d, type = "probs")
  if (is.null(dim(probs))) {                 # binary outcome: multinom returns P(second level) vector
    lv2 <- fit$lev; if (length(lv2) != 2L) lv2 <- c("0", "1")
    probs <- cbind(1 - probs, probs); colnames(probs) <- lv2
  }
  lev <- colnames(probs)
  pred <- lev[max.col(probs, ties.method = "first")]
  fo <- attr(fit, "formula")
  respname <- if (!is.null(fo)) all.vars(fo)[1] else "outcome_f"
  if (!respname %in% names(d)) respname <- "outcome_f"
  actual <- as.character(d[[respname]])
  chg <- actual %in% c("up", "down")
  up  <- actual == "up"; dn <- actual == "down"
  n <- length(actual)
  n_mode <- if (n) max(table(actual)) else 0L       # size of the most frequent actual category
  n_correct <- sum(pred == actual)
  list(
    count_r2        = mean(pred == actual),
    adj_count_r2    = if (n > n_mode) (n_correct - n_mode) / (n - n_mode) else NA_real_,
    change_count_r2 = if (any(chg)) mean(pred[chg] == actual[chg]) else NA_real_,
    up_r2           = if (any(up)) mean(pred[up] == "up") else NA_real_,
    down_r2         = if (any(dn)) mean(pred[dn] == "down") else NA_real_,
    n               = n
  )
}

#' Fit all four DG specifications and return fits plus a comparison table.
#'
#' @param data   design matrix from build_design().
#' @param blocks variable blocks from dg_var_blocks().
#' @param bootstrap_B if > 0, cluster-bootstrap SEs are computed for the FULL model (S4) only.
#' @return list(fits = named list of multinom fits, summary = data.frame, se_full = SE table or NULL).
run_dg_specs <- function(data, blocks, bootstrap_B = 0L, seed = 1L) {
  fos <- dg_spec_formulas(blocks)
  fits <- lapply(fos, function(fo) fit_mlogit(data, fo))
  summ <- do.call(rbind, Map(function(nm, f) {
    r <- count_r2(f)
    data.frame(spec = nm, n = r$n, edf = f$edf,
               logLik = as.numeric(stats::logLik(f)), AIC = stats::AIC(f),
               count_r2 = r$count_r2, adj_count_r2 = r$adj_count_r2,
               change_count_r2 = r$change_count_r2,
               up_r2 = r$up_r2, down_r2 = r$down_r2, row.names = NULL)
  }, names(fits), fits))
  se_full <- if (bootstrap_B > 0L) cluster_bootstrap_se(fits$S4_Full, B = bootstrap_B, seed = seed) else NULL
  list(fits = fits, summary = summ, se_full = se_full)
}

#' DG robustness: binary probit models for the price outcome (Appendix E, Tables 6-7).
#'
#' DG supplement the multinomial logit with simple probits. `type` selects the binary outcome:
#'   "change" -> 1 if the firm changed price (up OR down), 0 if no change (Table 6);
#'   "up"     -> 1 if price up,   0 otherwise (Table 7, increase equation);
#'   "down"   -> 1 if price down, 0 otherwise (Table 7, decrease equation).
#' The right-hand side is taken from `formula` (e.g. a dg_formula(blocks, which=...)); its response is
#' ignored and replaced by the chosen binary outcome. Fit with base-R glm(binomial(probit)); pair with
#' cluster_bootstrap_se()-style firm resampling for clustered inference if needed.
#'
#' @return a glm object with the model data / cluster / outcome type stashed as attributes.
fit_probit <- function(data, formula, type = c("change", "up", "down"), cluster = "CompanyID") {
  type <- match.arg(type)
  vars <- all.vars(formula)
  keep <- intersect(unique(c(vars, cluster, "outcome_f", "sector", "Survey")), names(data))
  d <- data[, keep, drop = FALSE]
  rhs_vars <- intersect(all.vars(stats::delete.response(stats::terms(formula))), names(d))
  need <- unique(c(rhs_vars, "outcome_f"))
  d <- d[stats::complete.cases(d[, need, drop = FALSE]), , drop = FALSE]
  if (nrow(d) == 0L) stop("no complete cases for this formula")
  a <- as.character(d$outcome_f)
  d$.y <- switch(type,
                 change = as.integer(a %in% c("up", "down")),
                 up     = as.integer(a == "up"),
                 down   = as.integer(a == "down"))
  rhs <- attr(stats::terms(formula), "term.labels")
  fo  <- stats::reformulate(if (length(rhs)) rhs else "1", response = ".y")
  fit <- stats::glm(fo, data = d, family = stats::binomial(link = "probit"))
  attr(fit, "model_data") <- d
  attr(fit, "cluster")    <- cluster
  attr(fit, "formula")    <- fo
  attr(fit, "ptype")      <- type
  fit
}

#' Optional ordered-probit robustness (down < same < up) via oglmx; no-op if oglmx is absent.
#'
#' Mirrors the BRS heteroskedastic ordered-probit specification. Returns the fitted oglmx object,
#' or invisibly NULL with a message when the package is not installed.
fit_oprobit <- function(data, formula, hetero = NULL) {
  if (!requireNamespace("oglmx", quietly = TRUE)) {
    message("package 'oglmx' not installed -- skipping ordered-probit robustness. ",
            "install.packages('oglmx') to enable.")
    return(invisible(NULL))
  }
  vars <- all.vars(formula)
  d <- data[stats::complete.cases(data[, vars, drop = FALSE]), , drop = FALSE]
  d$.y <- factor(d$outcome_f, levels = c("down", "same", "up"), ordered = TRUE)
  rhs <- stats::reformulate(attr(stats::terms(formula), "term.labels"), response = ".y")
  if (is.null(hetero)) {
    oglmx::oglmx(rhs, data = d, link = "probit", constantMEAN = TRUE, constantSD = FALSE)
  } else {
    oglmx::oglmx(rhs, as.formula(paste("~", paste(hetero, collapse = "+"))),
                 data = d, link = "probit")
  }
}
