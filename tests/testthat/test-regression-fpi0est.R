# Golden regression tests for fpi0est.
#
# For every scenario in helper-scenarios.R, run fpi0est and compare the
# sanitized output against tests/testthat/_reference/fpi0est_<label>.rds
# (generated on `main` via tests/testthat/regenerate-references.R).
#
# Tolerance: 1e-12 on continuous fields, identical on the discrete lambda pick.

test_that("fpi0est matches reference for every scenario", {
  # Dev-only: CRAN shouldn't spend ~30s on golden-snapshot regressions.
  # Reference files are also .Rbuildignore'd so the package tarball stays lean.
  skip_on_cran()
  scenarios <- sffdr_scenarios()

  for (nm in names(scenarios)) {
    s <- scenarios[[nm]]
    out <- run_scenario(s)
    actual <- .sanitize_fpi0(out$fp)

    ref_path <- reference_path(paste0("fpi0est_", s$label))
    if (!file.exists(ref_path)) {
      skip(sprintf(
        "Reference missing: %s. Run tests/testthat/regenerate-references.R from main.",
        ref_path
      ))
    }
    reference <- readRDS(ref_path)

    # Discrete: chosen lambda must match exactly
    expect_identical(
      actual$lambda,
      reference$lambda,
      info = sprintf("Scenario %s (%s): chosen lambda", nm, s$label)
    )
    expect_identical(
      actual$tableLambda_chosen,
      reference$tableLambda_chosen,
      info = sprintf("Scenario %s (%s): chosen mask", nm, s$label)
    )
    expect_identical(
      actual$tableLambda_lambda,
      reference$tableLambda_lambda,
      info = sprintf("Scenario %s (%s): lambda grid", nm, s$label)
    )

    # Continuous: within 1e-12
    expect_equal(
      actual$fpi0,
      reference$fpi0,
      tolerance = 1e-12,
      info = sprintf("Scenario %s (%s): fpi0 vector", nm, s$label)
    )
    expect_equal(
      actual$MISE,
      reference$MISE,
      tolerance = 1e-12,
      info = sprintf("Scenario %s (%s): MISE vector", nm, s$label)
    )
    expect_equal(
      actual$chosen_coef,
      reference$chosen_coef,
      tolerance = 1e-12,
      info = sprintf("Scenario %s (%s): chosen fit coefficients", nm, s$label)
    )
  }
})
