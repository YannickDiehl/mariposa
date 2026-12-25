# =============================================================================
# Weighted-statistics kernels
# =============================================================================
# THE single home for every weighted formula in the package. describe(),
# frequency(), the w_* functions, std()/center() and the rank tests all
# delegate here - a formula must never exist twice (audit lesson: the
# weighted variance once lived in six files and drifted).
#
# Conventions: SPSS frequency-weight semantics (sum(w) as N, sum(w)-1
# Bessel denominator, Type-2 skewness/kurtosis, SPSS HAVERAGE quantiles:
# Type 6 unweighted, the SPSS frequency-weight rule weighted).
# =============================================================================


# Statistical Computation Helpers
# -------------------------------

#' Calculate skewness using the SPSS Type-2 sample-corrected formula
#'
#' For unweighted data: type1_skew * sqrt(n*(n-1)) / (n-2)
#' where type1_skew = m3 / m2^(3/2) (population skewness).
#' For weighted data: substitutes n = sum(w) per SPSS frequency-weight convention.
#' Reference: Joanes & Gill (1998).
#'
#' @param x Numeric vector (length >= 3)
#' @param w Numeric vector of weights, or NULL
#' @return Numeric scalar
#' @noRd
.calc_skewness <- function(x, w = NULL) {
  if (is.null(w)) {
    n <- length(x)
    mean_x <- mean(x)
    m2 <- sum((x - mean_x)^2) / n
    m3 <- sum((x - mean_x)^3) / n
    type1_skew <- m3 / (m2^(3/2))
    type1_skew * sqrt(n * (n - 1)) / (n - 2)
  } else {
    w_sum <- sum(w)
    w_mean <- sum(x * w) / w_sum
    m2 <- sum(w * (x - w_mean)^2) / w_sum
    m3 <- sum(w * (x - w_mean)^3) / w_sum
    type1_skew <- m3 / (m2^(3/2))
    n <- w_sum
    type1_skew * sqrt(n * (n - 1)) / (n - 2)
  }
}

#' Calculate kurtosis using the SPSS sample-corrected formula
#'
#' Uses the Type 2 (sample excess kurtosis) formula matching SPSS FREQUENCIES output.
#' For unweighted data: G2 = ((n+1)*g2 + 6) * (n-1) / ((n-2)*(n-3))
#' where g2 = m4/m2^2 - 3 (population excess kurtosis).
#' For weighted data: Uses frequency-weighted N = sum(w) in place of n.
#' Reference: Joanes & Gill (1998), "Comparing measures of sample skewness and kurtosis"
#'
#' @param x Numeric vector of values (must have length >= 4)
#' @param w Numeric vector of weights, or NULL for unweighted
#' @param excess If TRUE, return excess kurtosis; if FALSE, return raw kurtosis
#' @return Numeric scalar
#' @noRd
.calc_kurtosis <- function(x, w = NULL, excess = TRUE) {
  if (is.null(w)) {
    # Unweighted: SPSS Type 2 sample excess kurtosis
    n <- length(x)
    mean_x <- mean(x)
    m2 <- sum((x - mean_x)^2) / n
    m4 <- sum((x - mean_x)^4) / n
    g2 <- m4 / (m2^2) - 3
    # Bias correction (Type 2 / SPSS formula)
    G2 <- ((n + 1) * g2 + 6) * (n - 1) / ((n - 2) * (n - 3))
    if (excess) G2 else G2 + 3
  } else {
    # Weighted: Use weighted N = sum(w) as effective frequency count
    w_sum <- sum(w)
    w_mean <- sum(x * w) / w_sum
    m2 <- sum(w * (x - w_mean)^2) / w_sum
    m4 <- sum(w * (x - w_mean)^4) / w_sum
    g2 <- m4 / (m2^2) - 3
    n <- w_sum  # SPSS treats sum of frequency weights as N
    G2 <- ((n + 1) * g2 + 6) * (n - 1) / ((n - 2) * (n - 3))
    if (excess) G2 else G2 + 3
  }
}



#' Weighted mid-ranks (frequency-weight convention)
#'
#' Mid-ranks each case would receive if it were replicated according to its
#' frequency weight: a tie group with total weight W_g occupying cumulative
#' weight positions (end - W_g, end] gets the mid-rank end - W_g + (W_g+1)/2.
#' For unit weights this reproduces rank(x, ties.method = "average") exactly,
#' and for integer weights it equals the mid-ranks of the expanded data set
#' (the SPSS WEIGHT BY convention). Used by all weighted rank tests.
#'
#' @param x Numeric vector of values to rank
#' @param w Numeric vector of weights (same length, no NAs)
#' @return Numeric vector of weighted mid-ranks
#' @noRd
.weighted_midranks <- function(x, w) {
  f <- factor(x)  # levels sort ascending for numeric input
  group_w <- as.numeric(tapply(w, f, sum))
  group_end <- cumsum(group_w)
  group_mid <- group_end - group_w + (group_w + 1) / 2
  group_mid[as.integer(f)]
}

#' Weighted Wilcoxon signed-rank core (frequency-weight convention)
#'
#' Shared implementation used by wilcoxon_test() and pairwise_wilcoxon() so
#' the two cannot drift apart (they previously duplicated this block and a
#' bias fix had to be applied twice). Substitutes sum(w) for n in the
#' standard variance formula; exact for integer frequency weights.
#'
#' @param d_no_ties Paired differences with zero differences removed
#' @param w_no_ties Corresponding weights
#' @return list with rankhat, V, E_V, Var_V, Z, p_value (two-sided), N_pop
#' @noRd
.weighted_signed_rank_z <- function(d_no_ties, w_no_ties) {
  abs_d <- abs(d_no_ties)
  rankhat <- .weighted_midranks(abs_d, w_no_ties)

  pos_in_ranked <- d_no_ties > 0
  V <- sum(w_no_ties[pos_in_ranked] * rankhat[pos_in_ranked])

  N_pop <- sum(w_no_ties)
  E_V <- N_pop * (N_pop + 1) / 4

  tie_groups_w <- tapply(w_no_ties, factor(abs_d), sum)
  tie_correction <- sum(tie_groups_w^3 - tie_groups_w)
  Var_V <- N_pop * (N_pop + 1) * (2 * N_pop + 1) / 24 - tie_correction / 48

  Z <- if (Var_V > 0) (V - E_V) / sqrt(Var_V) else 0

  list(rankhat = rankhat, V = V, E_V = E_V, Var_V = Var_V, Z = Z,
       p_value = 2 * stats::pnorm(abs(Z), lower.tail = FALSE), N_pop = N_pop)
}

#' Kendall pair sums for tau-b (weighted or unweighted)
#'
#' Each case counts w times (w = 1 unweighted), so the sums are those of the
#' data set with replicated cases; copies of one case are tied pairs. All
#' pair sums follow from the counts of the (x, y) cross-classification
#' instead of an O(n^2) loop over pairs: O(n log n + k_x * k_y) time and
#' O(k_y) extra memory, where k is the number of distinct values.
#'
#' @param x,y Numeric vectors without NAs (bare numbers, see .plain_numeric)
#' @param w Positive whole-number weights without NAs, or NULL for unweighted
#' @return list: n0 = number of pairs, S = concordant - discordant,
#'   untied_x = pairs not tied on x (n0 - Tx - Txy), untied_y likewise for
#'   y; untied_* is exactly 0 for a constant variable
#' @noRd
.kendall_pair_counts <- function(x, y, w = NULL) {
  if (is.null(w)) w <- rep(1, length(x))
  xr <- match(x, sort(unique(x)))
  yr <- match(y, sort(unique(y)))
  kx <- max(xr)
  ky <- max(yr)

  # Cases per occupied cell; cells ordered by x, then y
  key <- (xr - 1) * ky + yr
  ukey <- sort(unique(key))
  m <- as.numeric(rowsum(w, key))
  cx <- (ukey - 1) %/% ky + 1
  cy <- (ukey - 1) %% ky + 1

  # Pairs within groups of n cases: n (n - 1) / 2 each
  n_pairs <- function(n) sum(n * (n - 1)) / 2
  n0 <- n_pairs(sum(m))
  untied_x <- if (kx == 1) 0 else n0 - n_pairs(rowsum(m, cx))
  untied_y <- if (ky == 1) 0 else n0 - n_pairs(rowsum(m, cy))

  # S: sweep x upwards; `cnt` holds the cases of already-swept (smaller-x)
  # cells per y rank, so a cell pairs concordantly with the swept cases
  # below its y and discordantly with those above it.
  cnt <- numeric(ky)
  S <- 0
  for (idx in split(seq_along(ukey), cx)) {
    below <- cumsum(cnt)
    yk <- cy[idx]
    S <- S + sum(m[idx] * ((below[yk] - cnt[yk]) - (below[ky] - below[yk])))
    cnt[yk] <- cnt[yk] + m[idx]
  }

  list(n0 = n0, S = S, untied_x = untied_x, untied_y = untied_y)
}


# ============================================================================
# STATISTICAL CALCULATION FUNCTIONS
# ============================================================================

#' Validate and clean weights - central validation function
#' @noRd
.validate_and_clean_weights <- function(x, weights, na.rm = TRUE) {
  if (is.null(weights)) {
    return(list(x = x, weights = NULL, valid = TRUE))
  }
  
  # Basic validation checks
  if (length(weights) != length(x)) {
    cli_abort("Length of weights ({length(weights)}) does not match length of data ({length(x)}).", call = .user_env())
  }

  # Package-wide policy: negative weights are an error, never a fallback
  weights <- .plain_numeric(weights)
  .check_weights(weights)

  # SPSS WEIGHT BY excludes cases with a missing weight: no valid weight
  # means no cases (e.g. one group_by() group), never an unweighted result.
  # The entry helpers already reject a weights column without any valid
  # value, so this is reached per group or subset.
  if (all(is.na(weights))) {
    return(list(x = x[0], weights = weights[0], valid = TRUE))
  }
  
  # Remove missing values if requested
  if (na.rm) {
    complete_cases <- !is.na(x) & !is.na(weights)
    x_clean <- x[complete_cases]
    weights_clean <- weights[complete_cases]
  } else {
    x_clean <- x
    weights_clean <- weights
  }
  
  return(list(x = x_clean, weights = weights_clean, valid = TRUE))
}

# .effective_n() is defined in helpers.R — no local redefinition needed

#' Weighted mean
#' @noRd
.w_mean <- function(x, weights = NULL, na.rm = TRUE) {
  cleaned <- .validate_and_clean_weights(x, weights, na.rm)

  # No observed values: undefined, reported as NA (mean(numeric(0)) is NaN)
  if (all(is.na(cleaned$x))) return(NA_real_)

  if (!cleaned$valid || is.null(cleaned$weights)) {
    return(mean(cleaned$x, na.rm = na.rm))
  }
  
  if (sum(cleaned$weights, na.rm = TRUE) == 0) {
    return(NA_real_)
  }
  
  return(sum(cleaned$x * cleaned$weights, na.rm = na.rm) / sum(cleaned$weights, na.rm = na.rm))
}

#' Weighted median using cumulative weights approach
#' @noRd
.w_median <- function(x, weights = NULL, na.rm = TRUE) {
  # SPSS's median IS the HAVERAGE (Type-6) 50th percentile. Delegating to
  # .w_quantile() guarantees Median == Q50 in every output; the former
  # cumulative-weight step function disagreed with .w_quantile(0.5) for
  # fractional weights (audit finding).
  unname(.w_quantile(x, weights = weights, probs = 0.5, na.rm = na.rm))
}

#' Weighted variance with Bessel's correction
#' @noRd
.w_var <- function(x, weights = NULL, na.rm = TRUE) {
  cleaned <- .validate_and_clean_weights(x, weights, na.rm)
  
  if (!cleaned$valid || is.null(cleaned$weights)) {
    return(var(cleaned$x, na.rm = na.rm))
  }
  
  x_clean <- cleaned$x
  w_clean <- cleaned$weights
  
  if (length(x_clean) <= 1) return(NA_real_)
  
  # Calculate weighted variance using SPSS formula
  # SPSS uses: variance = sum(w * (x - w_mean)^2) / (V1 - 1)
  # where V1 = sum of weights
  w_mean <- .w_mean(x_clean, w_clean, na.rm = na.rm)
  V1 <- sum(w_clean, na.rm = na.rm)  # Sum of weights
  
  if (V1 <= 1) return(NA_real_)  # Need V1 > 1 for denominator
  
  numerator <- sum(w_clean * (x_clean - w_mean)^2, na.rm = na.rm)
  denominator <- V1 - 1  # SPSS formula: V1 - 1
  
  return(numerator / denominator)
}

#' Weighted standard deviation
#' @noRd
.w_sd <- function(x, weights = NULL, na.rm = TRUE) {
  return(sqrt(.w_var(x, weights, na.rm)))
}

#' Weighted standard error using SPSS formula
#' @noRd
.w_se <- function(x, weights = NULL, na.rm = TRUE) {
  cleaned <- .validate_and_clean_weights(x, weights, na.rm)
  
  if (!cleaned$valid || is.null(cleaned$weights)) {
    n <- sum(!is.na(x))
    return(sd(x, na.rm = na.rm) / sqrt(n))
  }
  
  # Calculate weighted standard error using SPSS formula
  # SPSS uses: SE = SD / sqrt(V1) where V1 = sum of weights
  V1 <- sum(cleaned$weights, na.rm = na.rm)
  
  if (V1 <= 0) return(NA_real_)
  
  w_sd <- .w_sd(cleaned$x, cleaned$weights, na.rm = na.rm)
  return(w_sd / sqrt(V1))  # SPSS formula: SD / sqrt(V1)
}

#' Weighted range (uses actual data range)
#' @noRd
.w_range <- function(x, weights = NULL, na.rm = TRUE) {
  cleaned <- .validate_and_clean_weights(x, weights, na.rm)

  # No observed values: NA, not diff(range(numeric(0))) = -Inf + warnings
  if (all(is.na(cleaned$x))) return(NA_real_)

  # Weights do not change the range: it is the span of the observed values
  diff(range(cleaned$x, na.rm = na.rm))
}

#' Minimum / maximum of the observed values (weights do not move them)
#'
#' SPSS DESCRIPTIVES reports Minimum and Maximum; like the range they are
#' properties of the observed values, not of the weights.
#' @noRd
.w_min <- function(x, weights = NULL, na.rm = TRUE) {
  cleaned <- .validate_and_clean_weights(x, weights, na.rm)
  if (all(is.na(cleaned$x))) return(NA_real_)
  min(cleaned$x, na.rm = na.rm)
}

#' @noRd
.w_max <- function(x, weights = NULL, na.rm = TRUE) {
  cleaned <- .validate_and_clean_weights(x, weights, na.rm)
  if (all(is.na(cleaned$x))) return(NA_real_)
  max(cleaned$x, na.rm = na.rm)
}

#' Weighted IQR using weighted quantiles
#' @noRd
.w_iqr <- function(x, weights = NULL, na.rm = TRUE) {
  q75 <- .w_quantile(x, weights, probs = 0.75, na.rm = na.rm)
  q25 <- .w_quantile(x, weights, probs = 0.25, na.rm = na.rm)
  return(q75 - q25)
}

#' Weighted quantiles (SPSS FREQUENCIES / EXAMINE HAVERAGE rule)
#'
#' Unweighted and weighted data follow the same SPSS algorithm for
#' frequency weights (unweighted: every weight 1, which is Type 6 / SPSS
#' HAVERAGE inside the data range; base R's default Type 7 is not
#' SPSS-compatible). Cases with
#' a weight of 0 (or missing) are dropped. The distinct values
#' x_1 < ... < x_k get the summed weights c_j and the cumulative weights
#' cc_j; W = cc_k. For a proportion p the position is tp = (W + 1) p:
#'   - tp < cc_1: x_1
#'   - otherwise i = max{j: cc_j <= tp} and g = tp - cc_i;
#'     g >= 1 gives x_{i+1}, g < 1 gives (1 - g) x_i + g x_{i+1}
#'     (g is not divided by c_{i+1})
#'   - i = k (tp >= W): SPSS prints system-missing, so the result is NA,
#'     unless all cases share one value (k = 1): then every percentile is
#'     that value
#' Checked against SPSS 32 FREQUENCIES for small unweighted and weighted
#' samples (tests/spss_reference/syntax/percentile_edges.sps).
#' p = 0 and p = 1 return the minimum and the maximum (w_quantile() labels
#' them Min and Max). With integer weights the rule is Type 6 on the data
#' with replicated cases, except that SPSS gives no value above position W.
#' Reproduces all SPSS 32 FREQUENCIES and EXAMINE percentiles of the audit
#' checks X1-X4 (tests/spss_reference/syntax/audit_checks.sps).
#'
#' @noRd
.w_quantile <- function(x, weights = NULL, probs = 0.5, na.rm = TRUE) {
  cleaned <- .validate_and_clean_weights(x, weights, na.rm)

  unweighted <- !cleaned$valid || is.null(cleaned$weights)
  if (unweighted && !na.rm && anyNA(cleaned$x)) {
    # Same error as before for missing values with na.rm = FALSE
    return(quantile(cleaned$x, probs = probs, na.rm = FALSE, type = 6))
  }

  out <- rep(NA_real_, length(probs))
  names(out) <- paste0(probs * 100, "%")

  x_clean <- cleaned$x
  if (unweighted) x_clean <- x_clean[!is.na(x_clean)]
  # Unweighted data: every case has weight 1 (SPSS HAVERAGE, Type 6)
  w_clean <- if (unweighted) rep(1, length(x_clean)) else cleaned$weights
  # na.rm = FALSE with a missing value: undefined
  if (anyNA(x_clean) || anyNA(w_clean)) return(out)

  keep <- w_clean > 0
  x_clean <- x_clean[keep]
  w_clean <- w_clean[keep]
  if (length(x_clean) == 0) return(out)

  vals <- sort(unique(x_clean))
  k <- length(vals)
  cw <- as.numeric(rowsum(w_clean, match(x_clean, vals), reorder = TRUE))
  cc <- cumsum(cw)
  W <- cc[k]
  # Cumulated fractional weights carry rounding noise; a position that
  # equals a cumulative weight must count as reaching it
  eps <- 1e-10 * (W + 1)

  out[] <- vapply(probs, function(p) {
    if (is.na(p)) return(NA_real_)
    if (p <= 0) return(vals[1])
    if (p >= 1) return(vals[k])
    tp <- (W + 1) * p
    if (k == 1 || tp < cc[1] - eps) return(vals[1])
    i <- max(which(cc <= tp + eps))
    if (i >= k) return(NA_real_)
    g <- max(tp - cc[i], 0)
    if (g >= 1 - eps) return(vals[i + 1])
    (1 - g) * vals[i] + g * vals[i + 1]
  }, numeric(1))
  out
}

#' Weighted skewness with bias correction
#' @noRd
.w_skew <- function(x, weights = NULL, na.rm = TRUE) {
  cleaned <- .validate_and_clean_weights(x, weights, na.rm)
  if (!cleaned$valid || is.null(cleaned$weights)) {
    xc <- if (na.rm) x[!is.na(x)] else x
    if (length(xc) < 3) return(NA_real_)
    return(.calc_skewness(xc, w = NULL))
  }
  if (length(cleaned$x) < 3) return(NA_real_)
  .calc_skewness(cleaned$x, w = cleaned$weights)
}

#' Weighted kurtosis (SPSS Type-2; delegates to .calc_kurtosis)
#' @noRd
.w_kurtosis <- function(x, weights = NULL, na.rm = TRUE, excess = TRUE) {
  cleaned <- .validate_and_clean_weights(x, weights, na.rm)
  if (!cleaned$valid || is.null(cleaned$weights)) {
    xc <- if (na.rm) x[!is.na(x)] else x
    if (length(xc) < 4) return(NA_real_)
    return(.calc_kurtosis(xc, w = NULL, excess = excess))
  }
  if (length(cleaned$x) < 4) return(NA_real_)
  .calc_kurtosis(cleaned$x, w = cleaned$weights, excess = excess)
}

#' Weighted mode (most frequent value by weight)
#' @noRd
.w_mode <- function(x, weights = NULL, na.rm = TRUE) {
  cleaned <- .validate_and_clean_weights(x, weights, na.rm)
  
  if (!cleaned$valid || is.null(cleaned$weights)) {
    # Unweighted mode
    x_clean <- if (na.rm) x[!is.na(x)] else x
    if (length(x_clean) == 0) return(NA_real_)
    
    freq_table <- table(x_clean)
    mode_val <- as.numeric(names(freq_table)[which.max(freq_table)])
    return(mode_val)
  }
  
  # Weighted mode
  x_clean <- cleaned$x
  w_clean <- cleaned$weights
  
  if (length(x_clean) == 0) return(NA_real_)
  
  unique_vals <- unique(x_clean)
  weighted_freqs <- numeric(length(unique_vals))
  
  for (i in seq_along(unique_vals)) {
    weighted_freqs[i] <- sum(w_clean[x_clean == unique_vals[i]], na.rm = na.rm)
  }
  
  mode_val <- unique_vals[which.max(weighted_freqs)]
  return(mode_val)
}


# ============================================================================
# WEIGHTED COVARIANCE AND CORRELATION (reliability(), efa())
# ============================================================================
# SPSS frequency-weight semantics like the kernels above: sum(w) is N, the
# denominator is sum(w) - 1. Moved here from R/reliability.R (weighted
# formulas live only in this file); behaviour unchanged.

#' Compute weighted covariance matrix (SPSS-compatible)
#' @description Uses frequency-weighted formula: cov = sum(w*(x-mx)*(y-my)) / (V1 - 1)
#' @noRd
.weighted_cov <- function(mat, w) {
  k <- ncol(mat)
  V1 <- sum(w)

  # Weighted means
  w_means <- colSums(mat * w) / V1

  # Center the data
  centered <- sweep(mat, 2, w_means)

  # Weighted covariance: (t(centered) %*% diag(w) %*% centered) / (V1 - 1)
  cov_mat <- (t(centered * w) %*% centered) / (V1 - 1)

  return(cov_mat)
}

#' Compute weighted correlation matrix from weighted covariance
#' @noRd
.weighted_cor <- function(mat, w) {
  cov_mat <- .weighted_cov(mat, w)
  sds <- sqrt(diag(cov_mat))
  cor_mat <- cov_mat / outer(sds, sds)
  # Ensure diagonal is exactly 1
  diag(cor_mat) <- 1
  return(cor_mat)
}

#' Compute weighted correlation between two vectors
#' @noRd
.weighted_cor_vec <- function(x, y, w) {
  V1 <- sum(w)
  mx <- sum(x * w) / V1
  my <- sum(y * w) / V1
  cov_xy <- sum(w * (x - mx) * (y - my)) / (V1 - 1)
  var_x <- sum(w * (x - mx)^2) / (V1 - 1)
  var_y <- sum(w * (y - my)^2) / (V1 - 1)
  if (var_x <= 0 || var_y <= 0) return(NA_real_)
  cov_xy / sqrt(var_x * var_y)
}

# ============================================================================
# WEIGHTED COUNTS (tables of the categorical and NPAR tests)
# ============================================================================
# SPSS applies WEIGHT BY to counts in two ways, kept here so that every
# function uses the same rule: CROSSTABS rounds the sum of the weights per
# cell (/COUNT ROUND CELL, the default), NPAR TESTS and NONPAR CORR round
# each case weight (IBM SPSS Statistics Algorithms: a case is replicated "as
# many times as indicated by the weight value rounded to the nearest
# integer"). Case weights of exactly .5 round half up (SPSS 32 check X13 in
# tests/spss_reference/syntax/audit_checks.sps: weights .5, 1.5, 2.5 give
# 1, 2, 3); how CROSSTABS rounds a cell sum of exactly .5 is unchecked.

#' Weighted cell counts, rounded per cell (SPSS /COUNT ROUND CELL)
#'
#' @param w Weights; cases with a missing weight or category are dropped
#' @param ... One or two named factors (or vectors) of the same length as
#'   `w`; their names become the table's dimnames names
#' @return A table of whole numbers; empty cells (unused factor levels) are 0
#' @noRd
.w_cell_counts <- function(w, ...) {
  f <- list(...)
  ok <- !is.na(w)
  for (x in f) ok <- ok & !is.na(x)
  tbl <- tapply(w[ok], lapply(f, function(x) x[ok]), sum)
  tbl[is.na(tbl)] <- 0
  as.table(round(tbl))
}

#' Case weights rounded to whole numbers (SPSS NPAR TESTS, NONPAR CORR)
#'
#' Half up, as SPSS does (floor(w + .5)); base R's round() rounds halves to
#' the even number (0.5 -> 0, 2.5 -> 2).
#'
#' @param w Weights (non-negative)
#' @return Numeric vector of rounded weights (NA stays NA)
#' @noRd
.w_round_case_weights <- function(w) {
  floor(w + 0.5)
}

# ============================================================================
# UNIANOVA UNDER WEIGHT BY (factorial_anova(), ancova())
# ============================================================================
# SPSS UNIANOVA rounds each case weight to a whole number and uses the
# rounded weights as frequencies: a case of weight 3 counts as three cases
# (N = sum of the rounded weights, error df = N - p). The rounding itself is
# .w_round_case_weights(); cases whose weight rounds to 0 are left out. The
# models are ordinary weighted lm() fits whose error df and covariance
# matrix are taken from the two helpers below.

#' Error df of an lm with the case weights as frequencies (SPSS WEIGHT BY)
#'
#' lm() with weights w gives the coefficients and weighted sums of squares
#' of the data set with every case repeated w times, but counts rows for the
#' error degrees of freedom (n - p). With frequency weights the model has
#' sum(w) cases, so the error df is sum(w) - p.
#'
#' @param model An lm fitted with whole-number weights (none of them 0) or
#'   without weights
#' @return sum(w) - rank; df.residual without weights
#' @noRd
.w_frequency_df <- function(model) {
  w <- stats::weights(model)
  if (is.null(w)) model$df.residual else sum(w) - model$rank
}

#' Covariance matrix of the coefficients with frequency weights
#'
#' vcov() of a weighted lm estimates sigma^2 as RSS_w / (n - p); with
#' frequency weights it is RSS_w / (sum(w) - p).
#'
#' @inheritParams .w_frequency_df
#' @return vcov(model) rescaled to the frequency-weight error df
#' @noRd
.w_frequency_vcov <- function(model) {
  stats::vcov(model) * .w_frequency_se_scale(model)^2
}

#' Factor from lm standard errors to frequency-weight standard errors
#'
#' sqrt((n - p) / (sum(w) - p)): multiplies a standard error computed with
#' the lm's residual variance (e.g. predict(se.fit = TRUE)); 1 without
#' weights.
#' @inheritParams .w_frequency_df
#' @noRd
.w_frequency_se_scale <- function(model) {
  sqrt(model$df.residual / .w_frequency_df(model))
}

#' One-way ANOVA F test with frequency weights
#'
#' Between- and within-group sums of squares of z over the groups g, each
#' case counted w times: df1 = k - 1, df2 = sum(w) - k. Without weights it
#' is the ordinary one-way ANOVA. Used for Levene's test of UNIANOVA (z =
#' absolute deviations from the cell centre or absolute model residuals).
#'
#' @param z Numeric vector
#' @param g Grouping factor (unused levels are dropped)
#' @param w Frequency weights or NULL
#' @return list(f, df1, df2, p)
#' @noRd
.w_oneway_f <- function(z, g, w = NULL) {
  if (is.null(w)) w <- rep(1, length(z))
  g <- droplevels(as.factor(g))
  w_g <- tapply(w, g, sum)
  m_g <- tapply(w * z, g, sum) / w_g
  n <- sum(w)
  m <- sum(w * z) / n
  ss_between <- sum(w_g * (m_g - m)^2)
  ss_within <- sum(w * (z - m_g[as.integer(g)])^2)
  df1 <- nlevels(g) - 1
  df2 <- n - nlevels(g)
  f <- (ss_between / df1) / (ss_within / df2)
  list(f = f, df1 = df1, df2 = df2,
       p = stats::pf(f, df1, df2, lower.tail = FALSE))
}

# ============================================================================
# LINEAR REGRESSION THROUGH THE ORIGIN (linear_regression())
# ============================================================================

#' Uncentred weighted sum of squares, sum(w * x^2)
#'
#' The total sum of squares of a regression through the origin (SPSS
#' REGRESSION /ORIGIN): deviations from zero instead of from the mean.
#'
#' @param x Numeric vector (no missing values)
#' @param w Frequency weights (NULL: every case counts once)
#' @return Numeric scalar
#' @noRd
.w_sum_sq <- function(x, w = NULL) {
  if (is.null(w)) sum(x^2) else sum(w * x^2)
}

# ============================================================================
# LOGISTIC REGRESSION (logistic_regression())
# ============================================================================

#' Hosmer-Lemeshow groups and contingency table (SPSS LOGISTIC REGRESSION)
#'
#' SPSS's grouping rule, reconstructed from SPSS 32 output: cases are sorted
#' by the predicted probability P(Y = 1); cases with identical probabilities
#' form one block that is never split. With W the sum of the weights (the
#' number of cases without weights) the target group size is
#' T = W / 10 rounded half up. Walking the blocks with the running weight S
#' of the current group, a block of weight b joins the group if the group is
#' empty or S + b / 2 <= T; otherwise it opens a new group. There are at most
#' `n_groups` groups: the last one takes all remaining blocks. Observed and
#' expected counts are weighted sums. Cases with a weight of zero take no
#' part (SPSS leaves them out of the analysis). The result depends only on
#' the data, not on the row order.
#'
#' @param y Observed outcome coded 0/1
#' @param p Predicted probabilities P(Y = 1)
#' @param w Frequency weights (NULL: every case counts once)
#' @param n_groups Maximum number of groups (SPSS: 10)
#' @return A data frame with one row per group: group, observed_0,
#'   expected_0, observed_1, expected_1, total
#' @noRd
.w_hosmer_lemeshow_table <- function(y, p, w = NULL, n_groups = 10) {
  if (is.null(w)) w <- rep(1, length(y))
  keep <- w > 0
  y <- y[keep]
  p <- p[keep]
  w <- w[keep]
  o <- order(p)
  y <- y[o]
  p <- p[o]
  w <- w[o]
  # Blocks of identical predicted probabilities
  block <- cumsum(c(TRUE, p[-1L] != p[-length(p)]))
  block_w <- as.numeric(rowsum(w, block, reorder = FALSE))
  target <- floor(sum(w) / n_groups + 0.5)
  block_grp <- integer(length(block_w))
  g <- 1L
  s <- 0
  for (k in seq_along(block_w)) {
    if (s > 0 && s + block_w[k] / 2 > target && g < n_groups) {
      g <- g + 1L
      s <- 0
    }
    block_grp[k] <- g
    s <- s + block_w[k]
  }
  grp <- block_grp[block]
  total <- as.numeric(rowsum(w, grp, reorder = FALSE))
  obs_1 <- as.numeric(rowsum(w * y, grp, reorder = FALSE))
  exp_1 <- as.numeric(rowsum(w * p, grp, reorder = FALSE))
  data.frame(group = seq_along(total),
             observed_0 = total - obs_1, expected_0 = total - exp_1,
             observed_1 = obs_1, expected_1 = exp_1,
             total = total)
}
