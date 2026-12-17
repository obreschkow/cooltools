# Parallel density trials from 7b46ddb

The start is trial 30b. The historical baseline is 7179c4d.
For each cycle run parallel.R profile on the preceding build and
the 240 regression checks, 48 benchmarks and 72 parallel.R check
comparisons on the trial. Timing reports comparisonN.csv compare
against historical, control and previous. threadsN.csv uses grid-bench.R
at 10M weighted particles, grid 512, with 1/2/4/8 threads. Columns are
algorithm, grid, threads, N, digest, median ms, peak R and process MiB,
then five samples. Compare to gridsFinal30.csv. repeatPN-version.csv
contains algorithm, threads, digest, median and seven samples in ms.
The candidate runs before the previous build on repeat. scaleP files
use parallel-scale.R with algorithm and thread count arguments, in
scaling.R format (seconds). Profile files show Rprof samples including
native calls, not per-worker wall time. All build experiments use copies.

## 31. Local moments (accepted)

Binning dominates the local native profile. Route dense unequal weights
through the histogram block scheduler with disjoint count, mass and
normalised moment updates. 8 threads at 10M fell from 70 to 50 ms on
repeat. scaleP31.csv runs 30b then 31, four then eight threads each.
100M fell from 601/612 to 559/404 ms with identical outputs and stable
peaks. R heap flat, 10M four-thread RSS varied by 11 MiB.
