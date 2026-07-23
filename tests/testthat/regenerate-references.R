# Regenerate golden reference snapshots for regression tests.
#
# Prerequisites:
#   - Run this from a checkout of `main` (not the refactor branch), so the
#     outputs snapshotted here reflect the pre-refactor behavior.
#   - The sffdr package must be installed from this source tree
#     (`devtools::install(quick=TRUE)` or `R CMD INSTALL .`).
#
# Recommended workflow:
#
#   git worktree add /tmp/sffdr-main main
#   cd /tmp/sffdr-main
#   cp <branch>/tests/testthat/helper-synth.R      tests/testthat/
#   cp <branch>/tests/testthat/helper-scenarios.R  tests/testthat/
#   cp <branch>/tests/testthat/regenerate-references.R tests/testthat/
#   R -e 'devtools::install(quick=TRUE); source("tests/testthat/regenerate-references.R")'
#   cp -r tests/testthat/_reference <branch>/tests/testthat/
#   cd <branch>
#   git worktree remove /tmp/sffdr-main
#
# Output: tests/testthat/_reference/<scenario>.rds, three per scenario
# (pi0_model_<label>, fpi0est_<label>, sffdr_<label>).

# Load sffdr from source if not already installed (works from a fresh worktree).
if (!"package:sffdr" %in% search()) {
  if (requireNamespace("pkgload", quietly = TRUE)) {
    pkgload::load_all(".", quiet = TRUE)
  } else {
    library(sffdr)
  }
}
library(withr)

source("tests/testthat/helper-synth.R")
source("tests/testthat/helper-scenarios.R")

dir.create(
  "tests/testthat/_reference",
  showWarnings = FALSE,
  recursive = TRUE
)

save_rds <- function(obj, name) {
  path <- file.path("tests/testthat/_reference", paste0(name, ".rds"))
  saveRDS(obj, path)
  message("Wrote ", path)
}

scenarios <- sffdr_scenarios()

for (nm in names(scenarios)) {
  s <- scenarios[[nm]]
  message(sprintf("[Scenario %s: %s]", nm, s$label))
  out <- run_scenario(s)

  save_rds(.sanitize_pi0_model(out$mpi0), paste0("pi0_model_", s$label))
  save_rds(.sanitize_fpi0(out$fp),        paste0("fpi0est_",   s$label))
  save_rds(.sanitize_sffdr(out$sf),       paste0("sffdr_",     s$label))
}

message(sprintf(
  "Done. Wrote %d scenarios x 3 snapshots = %d files.",
  length(scenarios),
  length(scenarios) * 3
))
