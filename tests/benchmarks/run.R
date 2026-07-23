# Benchmark harness for sffdr.
#
# Skipped by default. To run:
#   SFFDR_BENCH=1 Rscript tests/benchmarks/run.R
#
# Optionally also SFFDR_BENCH_LARGE=1 to include the 5M-scale run.
# Emits tests/benchmarks/reference.csv (rows are function/scale, columns
# are median time, memory allocated, number of iterations).

if (Sys.getenv("SFFDR_BENCH", "0") != "1") {
  message("SFFDR_BENCH != 1; benchmarks skipped.")
  quit(save = "no")
}

if (!requireNamespace("bench", quietly = TRUE)) {
  stop("Package 'bench' required for benchmarks.")
}
if (!requireNamespace("profmem", quietly = TRUE)) {
  stop("Package 'profmem' required for benchmarks.")
}

# Load sffdr from source if not installed (works from a fresh checkout).
if (!"package:sffdr" %in% search()) {
  if (requireNamespace("pkgload", quietly = TRUE)) {
    pkgload::load_all(".", quiet = TRUE)
  } else {
    library(sffdr)
  }
}
library(withr)
source("tests/testthat/helper-synth.R")

run_bench <- function(fn, ...) {
  args <- list(...)
  bench::mark(
    do.call(fn, args),
    iterations = 3L,
    check = FALSE,
    filter_gc = FALSE
  )
}

record <- function(rows) {
  path <- "tests/benchmarks/reference.csv"
  dir.create("tests/benchmarks", showWarnings = FALSE, recursive = TRUE)
  df <- do.call(rbind, rows)
  write.csv(df, path, row.names = FALSE)
  message("Wrote ", path)
}

scales <- list(
  list(n = 100000L,  label = "100k"),
  list(n = 1000000L, label = "1M")
)
if (Sys.getenv("SFFDR_BENCH_LARGE", "0") == "1") {
  scales <- c(scales, list(list(n = 5000000L, label = "5M")))
}

rows <- list()

for (sc in scales) {
  message(sprintf("[Scale %s]", sc$label))
  d <- synth_gwas(
    n_snps = sc$n,
    n_traits = 3,
    pi0 = 0.9,
    seed = 1L,
    weights = TRUE
  )
  mpi0 <- withr::with_seed(
    2026L,
    pi0_model(
      d$z,
      weights = d$weights,
      verbose = FALSE,
      min_snps_per_knot = 100
    )
  )

  # fpi0est
  bm_fp <- run_bench(
    function() {
      withr::with_seed(
        2026L,
        fpi0est(
          d$p,
          pi0_model_obj = mpi0,
          weights = d$weights,
          verbose = FALSE
        )
      )
    }
  )
  rows[[length(rows) + 1]] <- data.frame(
    function_name = "fpi0est",
    scale = sc$label,
    n = sc$n,
    median_s = as.numeric(bm_fp$median),
    mem_alloc_mb = as.numeric(bm_fp$mem_alloc) / 1024 / 1024,
    iterations = as.integer(bm_fp$n_itr),
    stringsAsFactors = FALSE
  )

  # sffdr (only reasonable on smaller scales — locfit predict path)
  if (sc$n <= 1000000L) {
    fp <- withr::with_seed(
      2026L,
      fpi0est(d$p, pi0_model_obj = mpi0, weights = d$weights, verbose = FALSE)
    )

    bm_sf <- run_bench(
      function() {
        sffdr(
          p.value = d$p,
          fpi0 = fp$fpi0,
          weights = d$weights,
          verbose = FALSE,
          seed = 2026L
        )
      }
    )
    rows[[length(rows) + 1]] <- data.frame(
      function_name = "sffdr",
      scale = sc$label,
      n = sc$n,
      median_s = as.numeric(bm_sf$median),
      mem_alloc_mb = as.numeric(bm_sf$mem_alloc) / 1024 / 1024,
      iterations = as.integer(bm_sf$n_itr),
      stringsAsFactors = FALSE
    )
  }
}

record(rows)

# Also emit a profmem trace for the 100K fpi0est call, for allocation forensics
message("Recording profmem trace for fpi0est @ 100K...")
d <- synth_gwas(100000L, 3, 0.9, seed = 1L, weights = TRUE)
mpi0 <- withr::with_seed(
  2026L,
  pi0_model(d$z, weights = d$weights, verbose = FALSE, min_snps_per_knot = 100)
)
trace <- profmem::profmem({
  withr::with_seed(
    2026L,
    fpi0est(d$p, pi0_model_obj = mpi0, weights = d$weights, verbose = FALSE)
  )
})
saveRDS(trace, "tests/benchmarks/profmem-fpi0est-100k.rds")
message("Wrote tests/benchmarks/profmem-fpi0est-100k.rds")
