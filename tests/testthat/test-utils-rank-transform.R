# Guards for the apply(z, 2, function(col) rank(col, ...) / n_valid) ->
# preallocated for-loop swap in pi0_model.R.

test_that("for-loop rank transform matches apply-based transform (with ties)", {
  set.seed(7L)
  n <- 500L
  k <- 3L
  z <- matrix(runif(n * k), nrow = n, ncol = k)
  # inject ties so the ties.method matters
  z[sample.int(n * k, 30)] <- 0.5

  # NAs in one column
  z[sample.int(n, 5), 2] <- NA_real_

  rank_by_apply <- apply(z, 2, function(col) {
    n_valid <- sum(!is.na(col))
    if (n_valid == 0) return(col)
    withr::with_seed(
      2026L,
      rank(col, ties.method = "random", na.last = "keep")
    ) / n_valid
  })

  rank_by_loop <- matrix(NA_real_, nrow = nrow(z), ncol = ncol(z))
  colnames(rank_by_loop) <- colnames(rank_by_apply)
  for (j in seq_len(ncol(z))) {
    col <- z[, j]
    n_valid <- sum(!is.na(col))
    if (n_valid == 0) {
      rank_by_loop[, j] <- col
      next
    }
    rank_by_loop[, j] <- withr::with_seed(
      2026L,
      rank(col, ties.method = "random", na.last = "keep")
    ) / n_valid
  }

  expect_equal(rank_by_loop, rank_by_apply, tolerance = 0)
})
