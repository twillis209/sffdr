# Golden regression tests for sffdr.
#
# Compares full sffdr output (fpvalues, fqvalues, flfdr, fpi0, fx) against
# tests/testthat/_reference/sffdr_<label>.rds. Tolerance 1e-12.

test_that("sffdr matches reference for every scenario", {
  # Dev-only: CRAN shouldn't spend ~30s on golden-snapshot regressions.
  # Reference files are also .Rbuildignore'd so the package tarball stays lean.
  skip_on_cran()
  scenarios <- sffdr_scenarios()

  for (nm in names(scenarios)) {
    s <- scenarios[[nm]]
    out <- run_scenario(s)
    actual <- .sanitize_sffdr(out$sf)

    ref_path <- reference_path(paste0("sffdr_", s$label))
    if (!file.exists(ref_path)) {
      skip(sprintf(
        "Reference missing: %s. Run tests/testthat/regenerate-references.R from main.",
        ref_path
      ))
    }
    reference <- readRDS(ref_path)

    for (field in c("fpvalues", "fqvalues", "flfdr", "fpi0", "fx")) {
      expect_equal(
        actual[[field]],
        reference[[field]],
        tolerance = 1e-12,
        info = sprintf("Scenario %s (%s): %s", nm, s$label, field)
      )
    }
  }
})
