# Golden regression tests for pi0_model.
#
# Compares (a) the deparsed formula and (b) the rank-transformed matrix
# against tests/testthat/_reference/pi0_model_<label>.rds. Formula is
# compared byte-for-byte (deparse1); zt is compared as numeric matrix at
# tolerance 1e-12.

test_that("pi0_model matches reference for every scenario", {
  # Dev-only: CRAN shouldn't spend ~30s on golden-snapshot regressions.
  # Reference files are also .Rbuildignore'd so the package tarball stays lean.
  skip_on_cran()
  scenarios <- sffdr_scenarios()

  for (nm in names(scenarios)) {
    s <- scenarios[[nm]]
    out <- run_scenario(s)
    actual <- .sanitize_pi0_model(out$mpi0)

    ref_path <- reference_path(paste0("pi0_model_", s$label))
    if (!file.exists(ref_path)) {
      skip(sprintf(
        "Reference missing: %s. Run tests/testthat/regenerate-references.R from main.",
        ref_path
      ))
    }
    reference <- readRDS(ref_path)

    expect_identical(
      actual$fmod_deparsed,
      reference$fmod_deparsed,
      info = sprintf("Scenario %s (%s): fmod", nm, s$label)
    )
    expect_equal(
      actual$zt,
      reference$zt,
      tolerance = 1e-12,
      info = sprintf("Scenario %s (%s): zt", nm, s$label)
    )
  }
})
