# Optimising kde2()

Work on `kde2-optimisation`. Keep main and the installed package untouched.
Improve elapsed time and aim for low peak R heap use and process RSS in
every workload. Treat differences below 1% as negligible. Evaluate trade-offs
across workloads and particle counts, prioritising large samples. Require
reproducible speedups above 20% to justify material memory increases.
Enforce a cumulative 20% cap on each peak relative to the original baseline,
never a fresh allowance per cycle. Preserve the public signature, defaults, validation, returned
structure, attributes, NA/NaN behaviour and numerical results exactly.
Preserve weighting, normalization, boundary conventions, transport and mask
semantics. Avoid approximate methods, relaxed floating point flags and
speedups obtained by increasing thread counts.

Consider established R and C++ libraries. Add dependencies only for substantial,
reproducible performance or maintenance benefits. Prefer portable, maintained
open-source options compatible with CRAN and GPL-3. Assess startup, memory and
build costs. Obtain approval before any system-wide dependency installation.
Log every experiment including rejections. Profile first, check exact regressions,
compare all 48 cases against both original and last accepted builds, and
repeat ambiguous measurements before committing an improvement.

## Procedure

Run from the repository root on macOS or Linux with the package build
toolchain, declared imports and linking dependencies, plus the existing
suggested package EBImage. Each shell invocation builds a copy in a
temporary library, then removes it on exit. Use a fresh output path each time.

```sh
sh tools/kde2/run.sh test
sh tools/kde2/run.sh bench /tmp/kde2-trial.csv
Rscript --vanilla tools/kde2/compare.R /tmp/kde2-trial.csv
```

For a focused run append scenario names after the CSV path, e.g. `vector large`.
Every assessment, including focused runs, must include all 12 ten-million-particle
cases. The runner adds them automatically and compare.R rejects missing cases.
Use `density10m scalar10m vector10m` alone to run just this mandatory set.
Profile one bottleneck, make one change, rerun tests and focused benchmarks,
then run the full matrix before accepting a change. Speedup above 1 means
faster. Review every positive memory delta and slowdown. Repeat noisy cases
against the original checkout on the same idle machine and reject confirmed performance
regressions and memory increases outside the rule above. Keep raw measurements and report tradeoffs. A partial comparison
or a passing test alone cannot establish an improvement.

## Reference

The baseline is cooltools 2.44 at `7179c4d92fde7d3f20ac3c8e5af734b9a9ce5943`.
Recorded on Darwin 27.2.0 arm64, Apple clang 21, R 4.6.2, EBImage 4.54.0,
Rcpp 1.1.2, RcppParallel 6.2.1, RcppEigen 0.5.0.1.1 and BH 1.93.0.1.
Keep tools/kde2/reference.rds and baseline.csv fixed. Never regenerate
fixtures from a candidate to clear a failure. The record mode is for a
deliberate new reference in a separate pristine source copy with no fixture.
Different FFT libraries, R versions or locales can affect exact comparisons.
Reproduce failures on the original version before attributing them to changes.

The test compares formals, complete outputs and error messages with the
frozen reference. It also checks probability integrals and exact masked
mass and flux across a million-row chunk boundary. Tests include all six
algorithms, auto/direct/FFT requests, both forms of grid specification,
reflections, scalar and vector fields, empty selections and degenerate inputs.

## Benchmark interpretation

All 48 cases use fixed random seeds, automatic backend selection and
nthreads=1. The six original scenarios run all six algorithms.
Small, dense, sparse and large measure
density. Scalar adds a scalar field and vector adds masked vector transport.
The mandatory scenarios run algorithms 0–3 (histogram, gaussian, local,
regional) on 10,000,000 uniform particles with weights drawn uniformly
from 0.1 to 2. The density10m and scalar10m grids are 512 × 512.
The vector10m grid is 256 × 256 with mask x[,1] > 0.4.
The CSV gives particle count, square grid side, distribution and weighting.
Inputs are shared by seed within each scenario. Several factors change
between scenarios, so isolate individual causes with follow-up profiling.

Each row uses a fresh Rscript process, one warm-up and five wall-clock
samples in milliseconds (X1 through X5). Input generation and explicit GC
are outside the timer. R_peak_MiB is the largest sum of R's Ncell and
Vcell high-water marks after resetting before each call. This is an upper
estimate since the two peaks may occur at different times. RSS_MiB uses
getrusage(RUSAGE_SELF) and includes resident native/C++ memory, runtime,
input construction, warm-up and all repeats. It measures the process
high-water mark, so startup can hide small changes. Neither measure is
cumulative allocation volume. Do not add them together.

For supplemental 100-million-particle density tests run scaling.R with
one index from 0 through 3 per process using the temporary KDE_LIB and
KDE_RSS from run.sh. Compare its digest against results/scale5new-<index>.csv
before interpreting timings. These scaling runs supplement the 48 cases.
See tools/kde2/OPTIMISATION.md for accepted and rejected trials.

After the density optimisation series, run the extra checks in edges.R,
weight-check.R, rounding.R and class-check.R with KDE_LIB set to the
isolated build. Compare density-check.R output against results/check5.txt
and verify-large.R against results/verify0.txt. The ten-cycle report is
tools/kde2/DENSITY-RESULTS.md. Retain both sweeps and investigate any
flagged row. The historical pause patch has already been applied.
Use copies for temporary experiments and leave Dropbox files in place.
