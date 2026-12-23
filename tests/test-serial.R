# Run from the repository root with Rscript tests/test-serial.R.
local({
  standalone <- new.env()
  sys.source("serialAdjusted.R", envir = standalone)
  source("smktt.R", local = TRUE)
  fit <- function(x) smktt(x, alpha = 0.05, wantplot = 0)
  equal <- function(x, y) isTRUE(all.equal(x, y, tolerance = 1e-12))

  # Three identical rank sequences. Var(S) = 3^2 * (50/3) = 150.
  complete <- cbind(
    year = rep(2001:2005, each = 3),
    season = rep(1:3, times = 5),
    value = c(1, 11, 21, 2, 12, 22, 3, 13, 23, 4, 16, 26, 5, 19, 29)
  )
  result <- fit(complete)
  expected <- 2 * pnorm(-29 / sqrt(150))
  stopifnot(result$Ss == 30, equal(result$Sigmas^2, 50),
            equal(result$p_serial, expected),
            equal(standalone$serialAdjusted(complete, 50, 29, 0.05), expected))

  # The two columns of ranks after filling gaps are (1,2,2,3) and
  # (1,2.5,2.5,2). Only years 2001 and 2003 form a shared observed pair.
  # The ordered sign sum is 2 and the centred rank cross-product sum is 2.
  gaps <- data.frame(
    year = rep(2001:2004, 2), season = rep(1:2, each = 4),
    value = c(0, NA, 2, 4, 1, 3, 3, NaN)
  )
  result <- fit(gaps)
  expected <- 2 * pnorm(-4 / sqrt(19/3 + (2 + 4 * 2)/3))
  stopifnot(equal(result$S_seasons, c(3, 2)), equal(result$Sens, 7/6),
            equal(result$Sigmas^2, 19/3), equal(result$p_serial, expected),
            equal(standalone$serialAdjusted(gaps, 19/3, 4, 0.05), expected))

  # With unequal counts, the seasonal mean ranks are 2 and 2.5.
  # The summed covariance is (6 + 4 * 6) / 3 = 10.
  unequal <- gaps
  unequal$value[8] <- 5
  check <- fit(unequal)
  stopifnot(check$Ss == 8, equal(check$Sigmas^2, 34/3),
            equal(check$p_serial, 2 * pnorm(-7 / sqrt(64/3))))

  # Omitted rows, unsorted records and missing replicates have the same effect.
  observed <- gaps[!is.na(gaps$value), ]
  duplicates <- rbind(gaps, c(2001, 1, NA), c(2003, 1, 4), c(2003, 1, 0))
  stopifnot(equal(fit(observed), result),
            equal(fit(duplicates[nrow(duplicates):1, ]), result))

  # Changing the offset in one season preserves its order and measured zeros
  # participate in comparisons just like other measurements.
  shifted <- gaps
  shifted$value[shifted$season == 1] <- shifted$value[shifted$season == 1] + 100
  stopifnot(equal(fit(shifted), result))

  # Compare an October water year with the same data already re-indexed.
  calendar <- gaps
  calendar$year <- gaps$year - (gaps$season == 1)
  calendar$season <- ifelse(gaps$season == 1, 10, 1)
  stopifnot(equal(smktt(calendar, 0.05, 0, StartSeason = 10), result))

  # A two-point season contributes a slope but no S or covariance. Exact
  # cancellation of opposite trends leaves no variance for a normal test.
  one <- cbind(2001:2004, 1, 1:4)
  sparse <- rbind(one, c(2001, 2, 8), c(2003, 2, 1))
  opposite <- rbind(one, cbind(2001:2004, 2, 4:1))
  stopifnot(equal(fit(sparse)$p_serial, fit(one)$p_value),
            is.na(fit(opposite)$p_serial),
            inherits(try(fit(cbind(2001:2004, 1, NA)), silent = TRUE), "try-error"))
})
message("Seasonal covariance and mid-rank tests passed.")
