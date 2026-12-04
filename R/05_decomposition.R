# =====================================================================================
# 05_decomposition.R  --  time-vs-state attribution and DG hazard-shape figures
# Project: State-/time-dependent pricing (Dixon-Grimme 2022 replication for NZ)
#
# The Dixon-Grimme headline is not a single coefficient but an ATTRIBUTION: how much of the
# predictability of actual price changes is carried by the time-dependence (Haz) block versus the
# state (Agg + Micro) blocks. DG measure this with the Adjusted Count R2 (Table 4) -- the share of
# outcomes predicted correctly BEYOND the naive "always predict no-change" rule -- so that is the
# DEFAULT metric attributed here. The changes-only Change Count R2 is retained as a diagnostic.
# This module turns the fitted models from 04_estimate_mlogit.R into:
#
#   (1) the full all-subsets table of Count R2 / Adjusted Count R2 / Change Count R2 over the blocks,
#   (2) a clean per-block attribution -- both "added-last" and a SHAPLEY value (the average marginal
#       contribution over all block orderings, which sums exactly to the full-vs-constant gain and
#       is the honest way to split credit when blocks are collinear, as inflation and era are here),
#   (3) a model-based hazard profile (H1-H4) and base-R figures: the increase hazard with its
#       annual spikes vs the monotone decrease hazard, and a bar chart of the attribution.
#
# Both extensions (06, 07) re-run this decomposition within inflation regimes / eras, so everything
# here is written to take a pre-built design subset.
#
# Depends on 01-04 and nnet. Figures use base graphics (no ggplot2). Pure base R otherwise.
# =====================================================================================

.BLOCK_NAMES <- c("Agg", "Haz", "Micro")

.all_subsets <- function(bn) {
  unlist(lapply(0:length(bn), function(k) utils::combn(bn, k, simplify = FALSE)),
         recursive = FALSE)
}

#' Rows eligible for a decomposition: complete cases on the UNION of all block variables (+ response).
#'
#' Every block subset (constant through full) is then fitted and scored on this one common sample, so
#' a coalition that happens to include a variable with missing values (e.g. a macro lag that is NA in
#' the first wave) cannot change the sample and have the resulting prevalence/difficulty shift be
#' mis-attributed to that block. Call once; pass the result to the subset fits.
dg_eligible <- function(design, blocks, which = c("Agg", "Haz", "Micro"), response = "outcome_f") {
  vars <- unlist(blocks[intersect(which, names(blocks))], use.names = FALSE)
  vars <- intersect(unique(c(vars, response)), names(design))
  if (!length(vars)) return(design)
  design[stats::complete.cases(design[, vars, drop = FALSE]), , drop = FALSE]
}

#' All-subsets fit table over the Agg / Haz / Micro blocks.
#'
#' Fits the 2^3 = 8 models (constant-only through full) and reports fit + predictability metrics.
#' @param design design matrix from build_design().
#' @param blocks variable blocks from dg_var_blocks().
#' @return data.frame: blocks, k, has_Agg/has_Haz/has_Micro, n, edf, logLik, AIC,
#'         count_r2, adj_count_r2, change_count_r2, up_r2, down_r2.
block_subsets_table <- function(design, blocks) {
  bn <- intersect(.BLOCK_NAMES, names(blocks))
  design <- dg_eligible(design, blocks, which = bn)   # one common sample for every subset
  subs <- .all_subsets(bn)
  rows <- lapply(subs, function(S) {
    fit <- fit_mlogit(design, dg_formula(blocks, which = S))
    r <- count_r2(fit)
    data.frame(
      blocks = if (length(S)) paste(S, collapse = "+") else "(constant)",
      k = length(S),
      has_Agg = "Agg" %in% S, has_Haz = "Haz" %in% S, has_Micro = "Micro" %in% S,
      n = r$n, edf = fit$edf, logLik = as.numeric(stats::logLik(fit)), AIC = stats::AIC(fit),
      count_r2 = r$count_r2, adj_count_r2 = r$adj_count_r2, change_count_r2 = r$change_count_r2,
      up_r2 = r$up_r2, down_r2 = r$down_r2, stringsAsFactors = FALSE)
  })
  tab <- do.call(rbind, rows)
  tab[order(tab$k, tab$blocks), , drop = FALSE]
}

#' Shapley attribution of a predictability metric across the three blocks.
#'
#' @param design design matrix.
#' @param blocks variable blocks.
#' @param metric which count_r2() element to attribute (default "adj_count_r2", DG's Adjusted Count R2).
#' @return list(shapley = named vector summing to full-minus-constant, total, values = subset values).
shapley_decomposition <- function(design, blocks, metric = "adj_count_r2") {
  bn <- intersect(.BLOCK_NAMES, names(blocks)); n <- length(bn)
  design <- dg_eligible(design, blocks, which = bn)    # score every coalition on one common sample
  cache <- new.env(parent = emptyenv())
  vkey <- function(S) if (length(S)) paste(sort(S), collapse = "+") else "(constant)"
  getv <- function(S) {
    k <- vkey(S); hit <- cache[[k]]; if (!is.null(hit)) return(hit)
    fit <- fit_mlogit(design, dg_formula(blocks, which = S))
    val <- count_r2(fit)[[metric]]; if (is.na(val)) val <- 0
    assign(k, val, envir = cache); val
  }
  phi <- setNames(numeric(n), bn)
  subs <- .all_subsets(bn)
  for (b in bn) {
    tot <- 0
    for (S in subs) {
      if (b %in% S) next
      w <- factorial(length(S)) * factorial(n - length(S) - 1) / factorial(n)
      tot <- tot + w * (getv(c(S, b)) - getv(S))
    }
    phi[b] <- tot
  }
  vals <- vapply(subs, getv, numeric(1)); names(vals) <- vapply(subs, vkey, character(1))
  list(shapley = phi, total = getv(bn) - getv(character(0)), values = vals, metric = metric)
}

#' "Added-last" attribution: full minus full-without-each-block.
#' @return named vector of marginal contributions (do NOT generally sum to the total under collinearity).
added_last_decomposition <- function(design, blocks, metric = "adj_count_r2") {
  bn <- intersect(.BLOCK_NAMES, names(blocks))
  design <- dg_eligible(design, blocks, which = bn)     # common sample across the drop-one fits
  vfull <- count_r2(fit_mlogit(design, dg_formula(blocks, which = bn)))[[metric]]
  setNames(vapply(bn, function(b) {
    vdrop <- count_r2(fit_mlogit(design, dg_formula(blocks, which = setdiff(bn, b))))[[metric]]
    (if (is.na(vfull)) 0 else vfull) - (if (is.na(vdrop)) 0 else vdrop)
  }, numeric(1)), bn)
}

#' Full attribution report (table + both attributions) for one design.
decomposition_report <- function(design, blocks, metric = "adj_count_r2") {
  list(
    table       = block_subsets_table(design, blocks),
    shapley     = shapley_decomposition(design, blocks, metric = metric),
    added_last  = added_last_decomposition(design, blocks, metric = metric),
    metric      = metric
  )
}

#' Run the Shapley time-vs-state decomposition WITHIN each level of a grouping variable.
#'
#' This is the workhorse both extensions use: split the design by `group` (an inflation regime, an
#' era, a recent/pre dummy, ...) and report, per group, the full-model Change Count R2 and the
#' Shapley contribution + share of each block. A rising state share (Agg+Micro) and falling Haz
#' share across ordered groups is the object the extensions test.
#'
#' @param design design matrix with the grouping column present.
#' @param blocks variable blocks from dg_var_blocks().
#' @param group  name of the grouping column in `design`.
#' @param metric count_r2() element to attribute (default "adj_count_r2", DG's Adjusted Count R2).
#' @param min_n  skip groups with fewer than this many complete rows (default 200).
#' @return data.frame: group, n, adj_count_r2, change_count_r2, count_r2, Agg, Haz, Micro (Shapley
#'         values), total, Haz_share, state_share.
decompose_by_group <- function(design, blocks, group, metric = "adj_count_r2", min_n = 200L) {
  if (!group %in% names(design)) stop(sprintf("'%s' not in design", group))
  g <- design[[group]]
  levs <- if (is.factor(g)) levels(droplevels(g[!is.na(g)])) else sort(unique(g[!is.na(g)]))
  rows <- lapply(levs, function(l) {
    sub <- design[!is.na(g) & g == l, , drop = FALSE]
    sub <- dg_eligible(sub, blocks)             # min_n and all fits use the common eligible sample
    if (nrow(sub) < min_n) return(NULL)
    sh <- shapley_decomposition(sub, blocks, metric = metric)
    full <- count_r2(fit_mlogit(sub, dg_formula(blocks, c("Agg", "Haz", "Micro"))))
    tot <- sum(sh$shapley)
    share <- function(x) if (abs(tot) < 1e-10) NA_real_ else x / tot
    data.frame(group = as.character(l), n = nrow(sub),
               adj_count_r2 = full$adj_count_r2,
               change_count_r2 = full$change_count_r2, count_r2 = full$count_r2,
               Agg = sh$shapley[["Agg"]], Haz = sh$shapley[["Haz"]], Micro = sh$shapley[["Micro"]],
               total = sh$total,
               Haz_share   = share(sh$shapley[["Haz"]]),
               state_share = share(sh$shapley[["Agg"]] + sh$shapley[["Micro"]]),
               row.names = NULL, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  out
}

#' Model-based hazard profile H1-H4 from a fitted (full) multinom.
#'
#' Varies duration within up-spells and within down-spells while holding every other regressor at
#' its sample mean (continuous) / reference, and reads off predicted probabilities:
#'   up-spell:   H1 = P(up | up-spell, tau)   ,  H4 = P(down | up-spell, tau)
#'   down-spell: H3 = P(down | down-spell, tau),  H2 = P(up   | down-spell, tau)
#'
#' @param fit a multinom from fit_mlogit() that includes dur_up and dur_dn.
#' @return data.frame: spell_dir, tau, p_up, p_same, p_down, haz, cross, family_haz, family_cross.
hazard_profile <- function(fit) {
  d <- attr(fit, "model_data")
  if (!"haz_dur" %in% names(d))
    stop("fit does not include the hazard block (haz_dur)")
  num <- names(d)[vapply(d, is.numeric, logical(1))]
  tmpl <- d[1, , drop = FALSE]
  for (v in num) tmpl[[v]] <- mean(d[[v]], na.rm = TRUE)   # hold numerics at their means

  lvls <- levels(d$haz_dur)
  g <- tmpl[rep(1, length(lvls)), , drop = FALSE]
  g$haz_dur <- factor(lvls, levels = lvls)
  p <- stats::predict(fit, newdata = g, type = "probs")
  if (is.null(dim(p))) {                        # binary fit -> vector; rebuild a named matrix
    lv2 <- fit$lev; if (length(lv2) != 2L) lv2 <- c("same", "up")
    p <- cbind(1 - p, p); colnames(p) <- lv2
  }
  full <- matrix(0, nrow(p), 3L, dimnames = list(NULL, c("up", "same", "down")))
  common <- intersect(colnames(p), colnames(full))
  full[, common] <- p[, common]                 # fill absent outcome classes with 0

  dir <- ifelse(grepl("^up", lvls), "up", "down")
  tau <- as.integer(sub("^(up|dn)", "", lvls))
  out <- data.frame(spell_dir = dir, tau = tau,
                    p_up = full[, "up"], p_same = full[, "same"], p_down = full[, "down"],
                    stringsAsFactors = FALSE)
  out$haz   <- ifelse(out$spell_dir == "up", out$p_up,   out$p_down)   # same-direction hazard (H1/H3)
  out$cross <- ifelse(out$spell_dir == "up", out$p_down, out$p_up)     # opposite move   (H4/H2)
  out$family_haz   <- ifelse(out$spell_dir == "up", "H1", "H3")
  out$family_cross <- ifelse(out$spell_dir == "up", "H4", "H2")
  out[order(out$spell_dir, out$tau), , drop = FALSE]
}

.open_device <- function(file, width = 9, height = 4.5) {
  ext <- tolower(tools::file_ext(file))
  if (ext == "png") grDevices::png(file, width = width * 120, height = height * 120, res = 120)
  else              grDevices::pdf(file, width = width, height = height)
}

#' Plot the increase- and decrease-spell hazard functions (DG Figure-style), base graphics.
#' @param profile output of hazard_profile(); @param file optional .pdf/.png path (else current device).
plot_hazard_functions <- function(profile, file = NULL, main = "Price-change hazards by duration") {
  if (!is.null(file)) .open_device(file)
  op <- graphics::par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
  # restore par WHILE the target device is still open, THEN close it -- otherwise restoring par
  # after dev.off() opens a stray default device (the spurious Rplots.pdf seen during the suite).
  on.exit({ graphics::par(op); if (!is.null(file)) grDevices::dev.off() })
  up <- profile[profile$spell_dir == "up", ]
  dn <- profile[profile$spell_dir == "down", ]
  if (nrow(up)) {
    graphics::plot(up$tau, up$haz, type = "b", pch = 19, ylim = c(0, max(up$haz, up$cross, 0.01)),
                   xlab = "quarters since last change", ylab = "P(price change)",
                   main = "Up-spell")
    graphics::lines(up$tau, up$cross, type = "b", pch = 1, lty = 2)
    graphics::legend("topright", c("H1 up-after-up", "H4 down-after-up"),
                     pch = c(19, 1), lty = c(1, 2), bty = "n", cex = 0.8)
  }
  if (nrow(dn)) {
    graphics::plot(dn$tau, dn$haz, type = "b", pch = 19, ylim = c(0, max(dn$haz, dn$cross, 0.01)),
                   xlab = "quarters since last change", ylab = "P(price change)",
                   main = "Down-spell")
    graphics::lines(dn$tau, dn$cross, type = "b", pch = 1, lty = 2)
    graphics::legend("topright", c("H3 down-after-down", "H2 up-after-down"),
                     pch = c(19, 1), lty = c(1, 2), bty = "n", cex = 0.8)
  }
  graphics::mtext(main, outer = TRUE, line = -1.5, cex = 1.1)
  invisible(file)
}

#' Bar chart of a per-block attribution (Shapley or added-last), base graphics.
plot_decomposition <- function(contrib, file = NULL,
                               main = "Contribution to Adjusted Count R-squared") {
  if (!is.null(file)) .open_device(file, width = 6, height = 4.5)
  op <- graphics::par(mar = c(4, 4, 3, 1))
  on.exit({ graphics::par(op); if (!is.null(file)) grDevices::dev.off() })
  graphics::barplot(contrib, ylab = "share of predictability", main = main,
                    col = "grey70", border = NA)
  graphics::abline(h = 0)
  invisible(file)
}
