# Helpers for cleaning, binning, and equivalence classes

bin_range <- function(x, breaks, labels = NULL, right = FALSE) {
  cut(x, breaks = breaks, labels = labels, include.lowest = TRUE, right = right)
}

remove_extreme_outliers <- function(x, sd_mult = 4) {
  m <- mean(x, na.rm = TRUE); s <- sd(x, na.rm = TRUE)
  x[x < (m - sd_mult * s) | x > (m + sd_mult * s)] <- NA
  x
}

equivalence_classes <- function(df, qids) {
  df$EC_ID <- as.integer(interaction(df[qids], drop = TRUE))
  df
}
