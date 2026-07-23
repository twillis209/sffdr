# Scenario table used by the regression tests AND by regenerate-references.R.
#
# The two must stay in lockstep: adding a scenario here means the test files
# will start expecting a new `_reference/*.rds` file, which the regeneration
# script produces. If they drift, tests skip with a message pointing at
# regenerate-references.R.

# ---- Standard runners so tests and regen use the same call shape ----

.run_pi0_model <- function(d, ...) {
  pi0_model(
    z = d$z,
    indep_snps = d$indep_snps,
    weights = d$weights,
    verbose = FALSE,
    ...
  )
}

.run_fpi0est <- function(d, mpi0, lambda = seq(0.05, 0.95, 0.05), ...) {
  fpi0est(
    p = d$p,
    pi0_model_obj = mpi0,
    indep_snps = d$indep_snps,
    weights = d$weights,
    lambda = lambda,
    verbose = FALSE,
    ...
  )
}

.run_sffdr <- function(d, fpi0_vec, monotone_method = "min", ...) {
  sffdr(
    p.value = d$p,
    fpi0 = fpi0_vec,
    weights = d$weights,
    monotone_method = monotone_method,
    verbose = FALSE,
    seed = 2026L,
    ...
  )
}

# ---- Sanitizers so RDS equality ignores fit-object state we don't compare ----

.sanitize_pi0_model <- function(x) {
  list(
    fmod_deparsed = deparse1(x$fmod),
    zt = x$zt
  )
}

.sanitize_fpi0 <- function(x) {
  chosen_idx <- which(x$tableLambda$chosen)
  list(
    fpi0 = x$fpi0,
    lambda = x$lambda,
    MISE = x$MISE,
    tableLambda_lambda = x$tableLambda$lambda,
    tableLambda_chosen = x$tableLambda$chosen,
    chosen_coef = coef(x$tableLambda$fpi0[[chosen_idx]])
  )
}

.sanitize_sffdr <- function(x) {
  list(
    fpvalues = x$fpvalues,
    fqvalues = x$fqvalues,
    flfdr = x$flfdr,
    fpi0 = x$fpi0,
    fx = x$fx
  )
}

# ---- Scenario table ----

sffdr_scenarios <- function() {
  list(
    A = list(
      label = "bmi_default",
      fixture = fixture_bmi(),
      lambda = seq(0.05, 0.95, 0.05),
      monotone_method = "min",
      pi0_model_args = list(min_discoveries = 100, min_snps_per_knot = 50)
    ),
    B = list(
      label = "bmi_weighted",
      fixture = fixture_bmi_weighted(),
      lambda = seq(0.05, 0.95, 0.05),
      monotone_method = "min",
      pi0_model_args = list(min_discoveries = 100, min_snps_per_knot = 50)
    ),
    C = list(
      label = "bmi_indep",
      fixture = fixture_bmi_indep(),
      lambda = seq(0.05, 0.95, 0.05),
      monotone_method = "min",
      pi0_model_args = list(min_discoveries = 100, min_snps_per_knot = 50)
    ),
    D = list(
      label = "synth_50k_weighted",
      fixture = synth_gwas(
        n_snps = 50000,
        n_traits = 3,
        pi0 = 0.9,
        seed = 7L,
        weights = TRUE
      ),
      lambda = seq(0.05, 0.95, 0.05),
      monotone_method = "min",
      pi0_model_args = list(min_discoveries = 300, min_snps_per_knot = 200)
    ),
    E = list(
      label = "bmi_lambda_narrow",
      fixture = fixture_bmi(),
      lambda = seq(0.1, 0.9, 0.1),
      monotone_method = "min",
      pi0_model_args = list(min_discoveries = 100, min_snps_per_knot = 50)
    ),
    F = list(
      label = "bmi_pava",
      fixture = fixture_bmi(),
      lambda = seq(0.05, 0.95, 0.05),
      monotone_method = "pava",
      pi0_model_args = list(min_discoveries = 100, min_snps_per_knot = 50)
    ),
    G = list(
      label = "bmi_na",
      fixture = fixture_bmi_na(),
      lambda = seq(0.05, 0.95, 0.05),
      monotone_method = "min",
      pi0_model_args = list(min_discoveries = 100, min_snps_per_knot = 50)
    )
  )
}

# Compute all three outputs for a scenario, wrapped in a fixed seed so
# tie-breaking is reproducible.
run_scenario <- function(s) {
  withr::with_seed(2026L, {
    mpi0 <- do.call(
      .run_pi0_model,
      c(list(d = s$fixture), s$pi0_model_args)
    )
    fp <- .run_fpi0est(s$fixture, mpi0, lambda = s$lambda)
    sf <- .run_sffdr(s$fixture, fp$fpi0, monotone_method = s$monotone_method)
    list(mpi0 = mpi0, fp = fp, sf = sf)
  })
}
