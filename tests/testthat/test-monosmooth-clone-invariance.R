# Whether or not monoSmooth_conditional/pava clones the input internally,
# they must not mutate the caller's density vector. This is the load-bearing
# invariant if we ever drop the internal clone() to save an allocation.

test_that("monoSmooth_conditional does not mutate its input", {
  set.seed(31L)
  n <- 500L
  pv <- sort(runif(n))
  d <- runif(n, 0.5, 1.5)
  g <- rep(1:5, each = n / 5L)

  d_snapshot <- d
  # Ordering as the caller would (by group, then p-value)
  o <- order(g, pv)
  out <- monoSmooth_conditional(pv[o], d[o], g[o])

  expect_identical(d, d_snapshot)
  # Sanity: within each group, the returned sequence is non-increasing
  for (grp in unique(g)) {
    keep <- g[o] == grp
    seq_vals <- out[keep]
    expect_true(all(diff(seq_vals) <= 1e-12))
  }
})

test_that("monoSmooth_pava does not mutate its input", {
  set.seed(32L)
  n <- 500L
  pv <- sort(runif(n))
  d <- runif(n, 0.5, 1.5)
  g <- rep(1:5, each = n / 5L)

  d_snapshot <- d
  o <- order(g, pv)
  out <- monoSmooth_pava(pv[o], d[o], g[o])

  expect_identical(d, d_snapshot)
  # PAVA output must be non-increasing within each group
  for (grp in unique(g)) {
    keep <- g[o] == grp
    seq_vals <- out[keep]
    expect_true(all(diff(seq_vals) <= 1e-12))
  }
})
