# Property / invariance tests that must hold regardless of implementation.
#
# Cheap synthetic data (N ~= 10K). Fixed seeds throughout. All comparisons
# at tolerance = 1e-12 unless a stronger claim is warranted.

test_that("fpi0est is deterministic under a fixed seed", {
  d <- synth_gwas(n_snps = 10000, n_traits = 3, seed = 11L, weights = TRUE)
  mpi0 <- withr::with_seed(
    2026L,
    pi0_model(d$z, weights = d$weights, verbose = FALSE, min_discoveries = 100)
  )

  a <- withr::with_seed(
    2026L,
    fpi0est(
      d$p,
      pi0_model_obj = mpi0,
      weights = d$weights,
      verbose = FALSE
    )
  )
  b <- withr::with_seed(
    2026L,
    fpi0est(
      d$p,
      pi0_model_obj = mpi0,
      weights = d$weights,
      verbose = FALSE
    )
  )

  expect_identical(a$lambda, b$lambda)
  expect_equal(a$fpi0, b$fpi0, tolerance = 1e-12)
  expect_equal(a$MISE, b$MISE, tolerance = 1e-12)
})

test_that("sffdr is deterministic under a fixed seed", {
  d <- synth_gwas(n_snps = 10000, n_traits = 3, seed = 12L, weights = TRUE)
  mpi0 <- withr::with_seed(
    2026L,
    pi0_model(d$z, weights = d$weights, verbose = FALSE, min_discoveries = 100)
  )
  fp <- withr::with_seed(
    2026L,
    fpi0est(d$p, pi0_model_obj = mpi0, weights = d$weights, verbose = FALSE)
  )

  a <- sffdr(
    p.value = d$p,
    fpi0 = fp$fpi0,
    weights = d$weights,
    verbose = FALSE,
    seed = 2026L
  )
  b <- sffdr(
    p.value = d$p,
    fpi0 = fp$fpi0,
    weights = d$weights,
    verbose = FALSE,
    seed = 2026L
  )

  for (field in c("fpvalues", "fqvalues", "flfdr", "fpi0", "fx")) {
    expect_equal(a[[field]], b[[field]], tolerance = 1e-12, info = field)
  }
})

test_that("Row permutation is invariant up to inverse permute (fpi0est)", {
  d <- synth_gwas(n_snps = 5000, n_traits = 3, seed = 13L, weights = TRUE)

  perm <- withr::with_seed(99L, sample.int(length(d$p)))
  inv <- order(perm)

  mpi0 <- withr::with_seed(
    2026L,
    pi0_model(d$z, weights = d$weights, verbose = FALSE, min_discoveries = 100)
  )
  mpi0_perm <- withr::with_seed(
    2026L,
    pi0_model(
      d$z[perm, ],
      weights = d$weights[perm],
      verbose = FALSE,
      min_discoveries = 100
    )
  )

  fp <- withr::with_seed(
    2026L,
    fpi0est(
      d$p,
      pi0_model_obj = mpi0,
      weights = d$weights,
      verbose = FALSE
    )
  )
  fp_perm <- withr::with_seed(
    2026L,
    fpi0est(
      d$p[perm],
      pi0_model_obj = mpi0_perm,
      weights = d$weights[perm],
      verbose = FALSE
    )
  )

  expect_identical(fp_perm$lambda, fp$lambda)
  expect_equal(fp_perm$fpi0[inv], fp$fpi0, tolerance = 1e-12)
})

test_that("NA rows in p or z propagate to fpi0=1 without breaking valid rows", {
  d <- synth_gwas(n_snps = 5000, n_traits = 3, seed = 14L, weights = TRUE)
  d_clean <- d
  d_na <- d
  na_idx <- withr::with_seed(88L, sample.int(length(d$p), 100))
  d_na$p[na_idx] <- NA_real_

  mpi0 <- withr::with_seed(
    2026L,
    pi0_model(
      d_clean$z,
      weights = d_clean$weights,
      verbose = FALSE,
      min_discoveries = 100
    )
  )

  fp_clean <- withr::with_seed(
    2026L,
    fpi0est(
      d_clean$p,
      pi0_model_obj = mpi0,
      weights = d_clean$weights,
      verbose = FALSE
    )
  )
  fp_na <- withr::with_seed(
    2026L,
    fpi0est(
      d_na$p,
      pi0_model_obj = mpi0,
      weights = d_na$weights,
      verbose = FALSE
    )
  )

  # NA'd rows should get fpi0 = 1 (the default from the fill step)
  expect_true(all(fp_na$fpi0[na_idx] == 1))
  # Non-NA'd rows should agree at fitted values with the clean run
  # (small drift possible because the NA'd rows are excluded from the fit).
  # We assert the maximum absolute difference is <= 1e-2 as a sanity bound;
  # a tighter identity would require running the same fit.
  keep <- setdiff(seq_along(d$p), na_idx)
  expect_lt(max(abs(fp_clean$fpi0[keep] - fp_na$fpi0[keep])), 1e-2)
})
