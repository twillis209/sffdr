# Synthetic GWAS fixture generator for regression tests.
#
# The generator produces data with:
#   - a fraction `pi0` of null p-values drawn uniformly on (0, 1)
#   - non-null p-values drawn from a Beta(0.5, 5) so they concentrate near 0
#   - one "informative" p-value column per trait, each with a partially-shared
#     null structure so pi0_model has some signal to latch onto
#
# Output is deterministic under `seed`. Fixtures produced here are used to
# snapshot fpi0est / sffdr / pi0_model outputs from `main` and then compared
# against the refactored code within `tolerance = 1e-12`.

synth_gwas <- function(
  n_snps = 10000,
  n_traits = 3,
  pi0 = 0.9,
  seed = 1L,
  weights = FALSE,
  indep_snps = FALSE,
  na_frac = 0
) {
  if (indep_snps && weights) {
    stop("Pick weights OR indep_snps, not both (matches sffdr's own guard).")
  }

  withr::with_seed(seed, {
    is_null <- runif(n_snps) < pi0
    p <- numeric(n_snps)
    p[is_null]  <- runif(sum(is_null))
    p[!is_null] <- rbeta(sum(!is_null), shape1 = 0.5, shape2 = 5)

    z <- matrix(NA_real_, nrow = n_snps, ncol = n_traits)
    for (j in seq_len(n_traits)) {
      # Informative trait: when the primary is non-null, the trait is more
      # likely to be non-null too. alpha_share controls how much more.
      alpha_share <- 0.3 + 0.2 * j / n_traits
      p_null_trait <- ifelse(is_null, pi0, pmax(pi0 - alpha_share, 0.1))
      trait_is_null <- runif(n_snps) < p_null_trait
      z[trait_is_null, j]  <- runif(sum(trait_is_null))
      z[!trait_is_null, j] <- rbeta(sum(!trait_is_null), 0.5, 5)
    }
    colnames(z) <- paste0("trait", seq_len(n_traits))

    w <- if (weights) runif(n_snps, 0.01, 1.0) else NULL
    idx <- if (indep_snps) rbinom(n_snps, 1, 0.7) == 1 else NULL

    if (na_frac > 0) {
      p[sample(n_snps, floor(na_frac * n_snps))] <- NA_real_
      z[sample(n_snps, floor(na_frac * n_snps)), 1] <- NA_real_
      if (!is.null(w)) {
        w[sample(n_snps, floor(na_frac * n_snps))] <- NA_real_
      }
    }

    list(
      p = p,
      z = z,
      weights = w,
      indep_snps = idx,
      is_null_true = is_null
    )
  })
}

# Standard scenario fixtures. Each returns a named list that maps 1:1 onto
# arguments passable to pi0_model() / fpi0est() / sffdr().

fixture_bmi <- function() {
  utils::data("bmi", package = "sffdr", envir = environment())
  list(
    p = sumstats$bmi,
    z = as.matrix(sumstats[, -1]),
    weights = NULL,
    indep_snps = NULL
  )
}

fixture_bmi_weighted <- function(seed = 42L) {
  d <- fixture_bmi()
  withr::with_seed(seed, {
    d$weights <- runif(length(d$p), 0.01, 1.0)
  })
  d
}

fixture_bmi_indep <- function(seed = 42L) {
  d <- fixture_bmi()
  withr::with_seed(seed, {
    d$indep_snps <- rbinom(length(d$p), 1, 0.7) == 1
  })
  d
}

fixture_bmi_na <- function(seed = 42L, na_frac = 0.05) {
  d <- fixture_bmi_weighted(seed)
  withr::with_seed(seed + 1L, {
    n <- length(d$p)
    d$p[sample(n, floor(na_frac * n))] <- NA_real_
    d$z[sample(n, floor(na_frac * n)), 1] <- NA_real_
    d$weights[sample(n, floor(na_frac * n))] <- NA_real_
  })
  d
}

# ---- reference file helpers ----

reference_path <- function(name) {
  file.path(
    testthat::test_path(),
    "_reference",
    paste0(name, ".rds")
  )
}

expect_matches_reference <- function(object, name, tolerance = 1e-12) {
  path <- reference_path(name)
  if (!file.exists(path)) {
    testthat::skip(sprintf(
      "Reference file missing: %s. Run tests/testthat/regenerate-references.R from main.",
      path
    ))
  }
  reference <- readRDS(path)
  testthat::expect_equal(object, reference, tolerance = tolerance)
}
