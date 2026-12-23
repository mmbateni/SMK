# Run from the repository root with Rscript tests/test-sens.R.
local({
  source("smktt.R", local = TRUE)
  fit <- function(x) smktt(x, alpha = 0.05, wantplot = 0)

  # Ten slopes per season. Sixteen of the 30 slopes are 1, so the two
  # middle slopes are both 1. The three individual medians are 1, 2, 2.
  balanced <- cbind(
    year = rep(2001:2005, each = 3),
    season = rep(1:3, times = 5),
    value = c(1, 11, 21, 2, 12, 22, 3, 13, 23, 4, 16, 26, 5, 19, 29)
  )
  result <- fit(balanced)
  stopifnot(result$Sens == 1, result$Ss == 30)

  # Six slopes of -2 across irregular year gaps, three zero slopes and
  # a singleton. The offset between seasons must never enter a slope.
  uneven <- rbind(
    cbind(c(2001, 2003, 2006, 2007), 1, c(0, -4, -10, -12)),
    cbind(c(2001, 2003, 2006), 2, c(20, 20, 20)),
    c(2001, 3, 500)
  )
  stopifnot(fit(uneven)$Sens == -2)

  # A two-year season contributes its one slope. With no pairs, return NA.
  short <- rbind(c(2001, 1, 0), c(2004, 1, 9), c(2004, 2, 7))
  stopifnot(fit(short)$Sens == 3, is.na(fit(short[c(1, 3), ])$Sens))

  # Zero slopes from tied observations must count with their multiplicity.
  flat <- balanced
  flat[flat[, 2] != 1, 3] <- 0
  stopifnot(fit(flat)$Sens == 0)
})
message("Seasonal Sen's slope tests passed.")
