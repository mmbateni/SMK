# Build one year-by-season matrix for both the trend test and its covariance.
# A missing observation is an absent cell or a cell with no usable measurements.
.smk_grid <- function(data, StartSeason = 1) {
  if (!(is.matrix(data) || is.data.frame(data)) || ncol(data) < 3L || !nrow(data))
    stop("Supply a non-empty matrix or data frame with year, season and value.")
  data <- as.matrix(data[, 1:3, drop = FALSE])
  if (!is.numeric(data)) stop("Year, season and value must be numeric.")
  year   <- as.double(data[, 1])
  season <- as.double(data[, 2])
  value  <- as.double(data[, 3])
  if (any(!is.finite(year)) || any(year != trunc(year)) ||
      any(!is.finite(season)) || any(season != trunc(season)) || any(season < 1))
    stop("Year and season must be non-missing integers with positive seasons.")
  if (any(is.infinite(value))) stop("Infinite measurements are not supported.")
  if (all(is.na(value))) stop("At least one observed measurement is required.")

  # Re-index before grouping so a water year stays together.
  if (!is.numeric(StartSeason) || length(StartSeason) != 1L ||
      !is.finite(StartSeason) || StartSeason != trunc(StartSeason) ||
      StartSeason < 1 || StartSeason > max(season))
    stop("StartSeason must be an integer between 1 and the largest season.")
  if (StartSeason != 1) {
    year <- year + (season >= StartSeason)
    season <- (season - StartSeason) %% max(season) + 1
  }

  # Ignore missing replicates before taking cell medians. Entirely absent
  # years have no sign or centred rank contribution. Keep actual year labels.
  keep <- !is.na(value)
  tapply(value[keep], list(year = year[keep], season = season[keep]), median)
}

# Hirsch & Slack (1984). Sum covariances over ordered pairs of distinct
# seasons. For each row, (sum x)^2 - sum(x^2) is the off-diagonal sum.
.smk_covariance <- function(X) {
  # Match the minimum sample size for the seasonal S statistics in smktt().
  X <- X[, colSums(!is.na(X)) >= 3L, drop = FALSE]
  if (ncol(X) < 2L) return(0)
  cross_terms <- function(x) sum(rowSums(x)^2) - sum(x^2)

  # Rank across years within each season. Centre on the observed mean rank.
  # A gap assigned that mean rank has exactly zero centred contribution.
  centred <- X
  for (j in seq_len(ncol(X))) {
    v <- X[, j]
    r <- rank(v, na.last = "keep", ties.method = "average")
    midrank <- (sum(!is.na(v)) + 1) / 2
    r[is.na(r)] <- midrank
    centred[, j] <- r - midrank
  }

  # Compare each year with later years, keeping only one block at a time.
  # A pair containing an unobserved value contributes no sign in that season.
  sign_sum <- 0
  for (i in seq_len(nrow(X) - 1L)) {
    later <- X[(i + 1L):nrow(X), , drop = FALSE]
    signs <- sign(sweep(later, 2L, X[i, ], FUN = "-"))
    signs[is.na(signs)] <- 0
    sign_sum <- sign_sum + cross_terms(signs)
  }
  (sign_sum + 4 * cross_terms(centred)) / 3
}

.smk_serial_p <- function(X, SumVars, ss) {
  cov_sum <- .smk_covariance(X)
  variance <- SumVars + cov_sum
  tol <- 32 * .Machine$double.eps * max(1, abs(SumVars), abs(cov_sum))
  if (variance < -tol)
    warning("Negative adjusted variance. Check that SumVars matches the observed data.")
  if (variance <= tol) return(NA_real_)

  # Preserve the existing serial test convention for a corrected score of zero.
  score <- if (ss == 0) 1 else abs(ss)
  2 * pnorm(-score / sqrt(variance))
}

# Supply SumVars and the continuity-corrected ss for the observed data.
# The alpha argument is retained for compatibility with existing calls.
serialAdjusted <- function(data, SumVars, ss, alpha) {
  .smk_serial_p(.smk_grid(data), SumVars, ss)
}
