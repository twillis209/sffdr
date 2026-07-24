# Profile a single fpi0est call at 100K to see where time actually goes.
# Used to check whether the sequential-loop overhead (strip_fit / rm() /
# per-iteration progress bar / score_lambda closure) is a real time cost
# or noise-level.
#
# Run: Rscript benchmarks/profile-fpi0est.R

if (!"package:sffdr" %in% search()) {
  if (requireNamespace("pkgload", quietly = TRUE)) {
    pkgload::load_all(".", quiet = TRUE)
  } else {
    library(sffdr)
  }
}
library(withr)
source("tests/testthat/helper-synth.R")

d <- synth_gwas(n_snps = 100000L, n_traits = 3, pi0 = 0.9, seed = 1L, weights = TRUE)
mpi0 <- withr::with_seed(
  2026L,
  pi0_model(d$z, weights = d$weights, verbose = FALSE, min_snps_per_knot = 100)
)

# Warm-up call so JIT / compilation isn't in the sample
invisible(withr::with_seed(
  2026L,
  fpi0est(d$p, pi0_model_obj = mpi0, weights = d$weights, verbose = FALSE)
))

Rprof(
  filename = "benchmarks/fpi0est-100k.Rprof",
  interval = 0.01,
  memory.profiling = FALSE,
  line.profiling = TRUE
)

for (i in 1:5) {
  invisible(withr::with_seed(
    2026L,
    fpi0est(d$p, pi0_model_obj = mpi0, weights = d$weights, verbose = FALSE)
  ))
}

Rprof(NULL)

message("Wrote benchmarks/fpi0est-100k.Rprof")
message("")
message("Top self-time functions:")
prof <- summaryRprof("benchmarks/fpi0est-100k.Rprof")
print(head(prof$by.self, 20))
message("")
message("Top total-time functions:")
print(head(prof$by.total, 20))
