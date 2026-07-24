# Benchmark delta: `main` vs `fpi0est-memory-refactor`

Run: `SFFDR_BENCH=1 Rscript benchmarks/run.R` from each branch,
same host (M3 Pro, sffdr-dev conda env, bench 1.1.4 / profmem 0.7.0).

## bench::mark medians (3 iterations)

| Function | Scale | Main s | Refactor s | Δ time | Main MB churn | Refactor MB churn | Δ churn |
|----------|-------|-------:|-----------:|-------:|--------------:|------------------:|--------:|
| fpi0est  | 100K  | 8.42   | 10.12      | +20%   | 12,614        | 12,559            | -0.4%   |
| fpi0est  | 1M    | 123.58 | 121.82     | -1.4%  | 136,004       | 135,451           | -0.4%   |
| sffdr    | 100K  | 2.30   | 2.35       | +2%    | 2,532         | 2,532             | ~0      |
| sffdr    | 1M    | 17.52  | 17.84      | +2%    | 13,382        | 13,451            | +0.5%   |

`mem_alloc` from `bench::mark` counts total bytes churned across the
run, not peak resident memory. Both branches allocate and free the same
working set, so total churn is essentially unchanged.

## profmem: fpi0est @ 100K (single call, 3 informative traits, weights on)

|                            | Main         | Refactor     | Δ       |
|----------------------------|-------------:|-------------:|--------:|
| Total bytes                | 13.22 GB     | 13.16 GB     | -0.4%   |
| Peak single allocation     | 15,200,048 B | 12,000,048 B | **-21%**|
| Number of allocations      | 19,897       | 16,979       | **-15%**|

The peak-single-allocation drop is the N x L fpi0_matrix going away
(main: `sapply(seq_along(lambda), ...)` allocates an N x 19 double matrix
= 15.2 MB at N=100K; refactor: MISE is scored inline against `ref_pi0`
and single-lambda `fpi0_i` vectors of size N = 800 KB each).

## Why is time not lower?

At 100K/1M, the working set fits comfortably in RAM, so the two paths
allocate the same total work and time is dominated by fastglm's linear
algebra. The refactor is expected to break even on time and win on
**peak memory** — precisely the OOM condition at 5M+ scale in an 8 GB VM
that motivated the change.

`benchmarks/profile-fpi0est.R` (Rprof, 5 iterations at 100K) confirms:

| Function                | Main s | Refactor s | Δ     |
|-------------------------|-------:|-----------:|------:|
| fpi0est (5 iters total) | 43.17  | 43.27      | +0.2% |
| fastglm::fastglm        | 40.70  | 41.18      | +1.2% |
| fastglmPure (C++ solver)| 39.90  | ~40.34     | +1.1% |
| fit_glm self-time       | 27.56  | 28.13      | +2.1% |
| `apply(z, 1, anyNA)`    |  0.64  | 0          | -100% |

~95% of fpi0est time is fastglm's Newton-Raphson iterations. Everything
else (strip_fit, score_lambda closure, rm(), progress bar, radix
ordering) is below the profiler's noise floor at 100K. The +20% figure
`bench::mark(iterations = 3)` reported at 100K is pure run-to-run
scatter; increase iterations for a tighter estimate.

## The scale that matters

fpi0est @ 5M was killed by the OOM killer on main (Ubuntu VM, 8 GB
memory) at ~42% through the fit loop. Root cause: 19 retained fastglm2
objects (each holding ~200-400 MB of fitted values + residuals +
linear predictors) + a 760 MB N x L matrix ≈ 4-8 GB peak alongside
the design matrix and Rosetta overhead.

The refactor retains at most 2 fits at a time (current + running best,
both stripped of N-length state) + `ref_pi0`. Predicted peak retention
falls from ~5 GB to ~500 MB at N=5M — the ~10x margin that turns
"OOM" into "runs comfortably".

To empirically confirm, run `SFFDR_BENCH=1 SFFDR_BENCH_LARGE=1 Rscript
benchmarks/run.R` on both branches (needs ~24 GB RAM total).
