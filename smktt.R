# Load the shared implementation relative to this script, including when
# source("path/to/smktt.R") is called from another working directory.
local({
  directory <- "."
  for (i in rev(seq_len(sys.nframe()))) {
    frame <- sys.frame(i)
    if (identical(sys.function(i), base::source)) {
      path <- frame$ofile
    } else if (identical(sys.function(i), base::sys.source)) {
      path <- frame$file
    } else next
    if (is.character(path) && !isTRUE(frame$chdir)) directory <- dirname(path)
    break
  }
  sys.source(file.path(directory, "serialAdjusted.R"), envir = parent.env(environment()))
})

smktt <- function(datain, alpha, wantplot = 0, StartSeason = 1) {
  X <- .smk_grid(datain, StartSeason)
  years <- as.numeric(rownames(X))
  Seasons <- as.numeric(colnames(X))
  NumOfSeasons <- length(Seasons)
  nyears <- max(years) - min(years) + 1

  # Each column is already sorted by year. Retain actual years for Sen slopes.
  cells <- which(!is.na(X), arr.ind = TRUE)
  datain <- cbind(year = years[cells[, 1]], season = Seasons[cells[, 2]],
                  value = X[cells])

  # Kendall statistics and all pairwise slopes for one season.
  ktaub <- function(data, alpha) {
    x <- data[, 1]   # years
    y <- data[, 3]   # observed values
    n <- length(x)

    if (n < 2) {
      return(list(S = 0, D = 1, Dall = 1, var = 0, nvar = 0,
                  tau_b = 0, slopes = numeric(0)))
    }

    npairs     <- n * (n - 1) / 2
    concordant <- 0L
    discordant <- 0L
    slopes     <- numeric(npairs)
    n_slopes   <- 0

    for (i in 1:(n - 1)) {
      for (j in (i + 1):n) {
        dy <- y[j] - y[i]
        if (!is.na(dy)) {
          if      (dy > 0) concordant <- concordant + 1L
          else if (dy < 0) discordant <- discordant + 1L

          # Keep every defined slope, including repeated and zero slopes.
          dx <- x[j] - x[i]
          if (dx != 0) {
            n_slopes <- n_slopes + 1
            slopes[n_slopes] <- dy / dx
          }
        }
      }
    }

    S <- concordant - discordant

    # Group-based tie correction: sum of t_i*(t_i-1)/2 over all tied groups.
    tie_corr <- function(v) {
      tbl <- as.numeric(table(v))
      sum(tbl * (tbl - 1) / 2)
    }
    ties_x <- tie_corr(x)
    ties_y <- tie_corr(y)

    D    <- sqrt((npairs - ties_x) * (npairs - ties_y))
    Dall <- npairs
    tau_b <- if (D > 0) S / D else 0

    # Full variance of S (Kendall 1975; Helsel & Hirsch 2002)
    # Includes cross-product correction terms for ties in both x and y.
    tx <- as.numeric(table(x))
    ty <- as.numeric(table(y))
    tx <- tx[tx > 1]
    ty <- ty[ty > 1]

    term1 <- n * (n - 1) * (2 * n + 5)
    if (length(tx) > 0) term1 <- term1 - sum(tx * (tx - 1) * (2 * tx + 5))
    if (length(ty) > 0) term1 <- term1 - sum(ty * (ty - 1) * (2 * ty + 5))
    varS <- term1 / 18

    if (n > 2 && length(tx) > 0 && length(ty) > 0) {
      varS <- varS +
        (sum(tx * (tx - 1) * (tx - 2)) * sum(ty * (ty - 1) * (ty - 2))) /
        (9 * n * (n - 1) * (n - 2)) +
        (sum(tx * (tx - 1)) * sum(ty * (ty - 1))) /
        (2 * n * (n - 1))
    }

    # Naive variance (no tie corrections) — used for comparison
    nvarS <- n * (n - 1) * (2 * n + 5) / 18

    length(slopes) <- n_slopes
    list(S = S, D = D, Dall = Dall, var = varS, nvar = nvarS,
         tau_b = tau_b, slopes = slopes)
  }

  # Initialise per-season accumulation vectors
  S_vec     <- numeric(NumOfSeasons)
  D_vec     <- numeric(NumOfSeasons)
  Dall_vec  <- numeric(NumOfSeasons)
  vars_vec  <- numeric(NumOfSeasons)
  nvars_vec <- numeric(NumOfSeasons)
  slopes_by_season <- vector("list", NumOfSeasons)
  minn      <- nyears   # will track the minimum number of years across seasons

  for (ii in seq_len(NumOfSeasons)) {
    data_s <- datain[datain[, 2] == Seasons[ii], , drop = FALSE]
    ns     <- nrow(data_s)         # number of years with data for this season

    if (ns < minn) minn <- ns      # track minimum sample size across seasons

    # Two distinct years define one slope even if the test skips the season.
    res <- ktaub(data_s, alpha)
    slopes_by_season[[ii]] <- res$slopes

    if (ns < 3) {
      # Preserve the existing minimum sample size for the test statistics.
      S_vec[ii]     <- 0
      D_vec[ii]     <- 1
      Dall_vec[ii]  <- 1
      vars_vec[ii]  <- 0
      nvars_vec[ii] <- 0
      next
    }

    S_vec[ii]     <- res$S
    D_vec[ii]     <- res$D
    Dall_vec[ii]  <- res$Dall
    vars_vec[ii]  <- res$var
    nvars_vec[ii] <- res$nvar
  }

  S     <- S_vec
  D     <- D_vec
  Dall  <- Dall_vec
  vars  <- vars_vec
  nvars <- nvars_vec

  # Hirsch, Slack & Smith (1982, p. 117): one median over all within-season pairs.
  slopes <- unlist(slopes_by_season, use.names = FALSE)
  Sens <- if (length(slopes) > 0L) median(slopes) else NA_real_

  # Aggregate statistics across all seasons
  Ss      <- sum(S)
  taubsea <- sum(S) / sum(D)
  tausea  <- sum(S) / sum(Dall)
  Sigmas  <- sqrt(sum(vars))
  nSigmas <- sqrt(sum(nvars))
  SumVars <- sum(vars)

  # Continuity correction (applied when fewest-data season has < 10 years)
  ss <- Ss
  if (minn < 10) {
    if (Ss > 0) {
      ss <- Ss - 1
    } else if (Ss == 0) {
      ss <- 0
    } else if (Ss < 0) {
      ss <- Ss + 1
    } else if (is.na(Ss)) {
      stop("This function cannot process NaNs. Please remove records with NaNs.")
    }
    if (Ss == 1) {
      cat("\nSMKTT Message: When n-years for a season is less than 10 and S=1,")
      cat("\n              Continuity correction is setting S = 0.")
      cat("\n              This will affect calculated significance.\n")
    }
  }

  # ---- Test for homogeneity of trends across seasons ----
  # van Belle & Hughes (1984):
  #   Z_i  = S_i / sqrt(Var_i)        (no continuity correction)
  #   chi2 = sum(Z_i^2) - K * mean(Z)^2
  # K counts the seasons with a positive variance. If the K seasons are
  # independent and homogeneous, chi2 is approximately chi^2(K - 1).
  valid <- vars > 0
  z_seasons <- S[valid] / sqrt(vars[valid])
  K <- length(z_seasons)
  chi_df <- K - 1
  chi_sq <- if (K > 1) sum((z_seasons - mean(z_seasons))^2) else NA_real_
  p_homogeneity <- if (K > 1) pchisq(chi_sq, df = chi_df,
                                     lower.tail = FALSE) else NA_real_

  # ---- Significance tests ----
  z_stat  <- if (Sigmas > 0) ss / Sigmas else 0
  # As in sktt.m: a corrected score of zero is tested as S = 1, so that the
  # p-value is not 1. z, Ss and tau are not changed.
  two_sided <- function(score, sigma) {
    if (sigma > 0) 2 * pnorm(-abs(score) / sigma) else 1
  }
  p_value <- two_sided(if (ss == 0) 1 else ss, Sigmas)
  if (ss == 0 && Sigmas > 0) {
    cat(sprintf("\nSMKTT Message: corrected S = 0. p-value computed with S = 1; report as p > %.5f.\n",
                p_value))
  }

  # Significance flag, based on the p-value that assumes independent seasons.
  h <- as.integer(Sigmas > 0 && p_value <= alpha)

  # McBride (2000) retest for a significant trend with a zero Sen's slope:
  # recompute with the variance that ignores ties. The result is only printed;
  # p_value and h are not changed.
  if (h == 1L && isTRUE(Sens == 0)) {
    p_retest <- two_sided(ss, nSigmas)
    cat("\nSMKTT Message: significant seasonal trend with Sen's slope = 0.")
    cat(sprintf("\n              Retested without tie corrections: p = %.5f, %s.\n",
                p_retest,
                if (p_retest <= alpha) "still significant" else "not significant"))
  }

  # Use the same cells, counts and missing-data policy as the seasonal tests.
  p_serial <- .smk_serial_p(X, SumVars, ss)

  # ---- Optional trend plot ----
  # wantplot = 1 draws the annual-median time series with the Sen's slope line.
  if (!is.na(wantplot) && wantplot == 1) {
    years_u  <- sort(unique(datain[, 1]))
    vals_ann <- tapply(datain[, 3], datain[, 1], median, na.rm = TRUE)

    # Sen's slope line: passes through (median_year, median_value)
    x_med     <- median(years_u)
    y_med     <- median(vals_ann, na.rm = TRUE)
    intercept <- y_med - Sens * x_med

    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))

    plot(years_u, vals_ann,
         type = "b", pch = 16, col = "steelblue", lwd = 1.5,
         xlab = "Year", ylab = "Value",
         main = "Seasonal Mann-Kendall Trend Test")

    abline(a = intercept, b = Sens, col = "red", lwd = 2, lty = 2)

    legend("topleft", bty = "n",
           legend = c(
             "Annual median",
             sprintf("Sen's slope = %.4f", Sens),
             sprintf("p = %.4f  (z = %.3f)", p_value, z_stat)
           ),
           col = c("steelblue", "red", NA),
           lty = c(1, 2, NA), pch = c(16, NA, NA))
  }

  # ---- Return results ----
  list(
    Ss             = Ss,            # overall Mann-Kendall S statistic
    S_seasons      = S,             # per-season S statistics
    tau_b          = taubsea,       # Kendall's tau-b (with tie correction)
    tau            = tausea,        # Kendall's tau (no tie correction)
    Sens           = Sens,          # median of all within-season pairwise slopes
    z              = z_stat,        # standardised Z statistic
    p_value        = p_value,       # two-tailed p-value
    h              = h,             # 1 if p_value <= alpha, otherwise 0
    p_serial       = p_serial,      # serial-correlation-adjusted p-value
    p_homogeneity  = p_homogeneity, # p-value for between-season trend homogeneity
    chi_sq         = chi_sq,        # chi-square statistic for homogeneity test
    Sigmas         = Sigmas,        # sqrt(sum of seasonal variances)
    NumOfSeasons   = NumOfSeasons,
    nyears         = nyears
  )
}
