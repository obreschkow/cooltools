# kde2 optimisation log

Checkpoint c4e9c5a packages the frozen baseline from 7179c4d. Each trial
uses a temporary source copy and isolated R library. Raw CSVs in results/
follow baseline.csv. The control uses the unchanged checkpoint with the
same runner and all mandatory cases enabled. Keep these separate from
the historical reference. Differences in process startup, allocator state
and background load also affect measurements of unchanged paths.

## Matched profiling

Run profile.R using KDE_LIB set to the temporary library. The diagnostic
uses the same ten million positions and weights for all modes (seed 726).
Rprof samples every 5 ms. These are single-call diagnostics and CPU sample
shares, not benchmark medians. The separate full matrix uses different
seeds per scenario.

| Grid | Algorithm | Density s | Scalar s | Masked vector s |
|---|---|---:|---:|---:|
| 256 | histogram | 0.137 | 0.499 | 0.602 |
| 256 | regional | 0.355 | 0.668 | 0.819 |
| 512 | histogram | 1.039 | 1.233 | 1.739 |
| 512 | regional | 2.656 | 4.572 | 5.103 |

The 512 grid hits the global near-edge guard. At that resolution griddata
accounts for 76.7% of histogram scalar samples and 86.6% of regional scalar
samples. Histogram has no smoothing. Regional also re-bins classes when the
two pixel conventions differ. The cost is mostly repeated particle grouping,
not a property of scalar arithmetic. The 256 grid avoids this path, exposing
the cost of copying and selecting chunks. See results/profile0.txt.

## Cycle 1 — weighted edge binning

Investigated the existing data.table grouped sums. Its forderv took 56.8%
of regional scalar samples. With preselected rows, known rectangular limits
and a dense output, sorting by index is unnecessary. Trial uses a bounded
Rcpp pass over each weighted chunk with griddata's divide-then-multiply,
ceiling, clamping and per-chunk normalization. Keep the existing count,
non-double and disabled GForce paths. Reuse current Rcpp and data.table
dependencies. An additional general grouping or convolution library would
not remove this sorting cost or guarantee the same reduction order.

Tests passed 99 exact and invariant checks, one chunk boundary check and
three additional weighted grid comparisons. No fixture changes.

Accepted. The four scalar10m medians fell from 1268/1292/3247/4365 ms
to 447/531/1139/1379 ms and repeated at 414/480/1080/1358 ms.
Both memory measures fell on all four in both trials against the frozen
baseline and fresh control. Other matrix inputs bypass the changed branch.
They show substantial measurement scatter, including slower density10m regional
timings (398 and 393 vs 356 ms) and higher vector10m Gaussian RSS. The original
build itself took 166 ms for vector Gaussian vs 97 ms historically and the
trial repeated at 163 ms. The initial 0.5 MiB small-case R heap shift is
also present on the control. No confirmed increase attributable to this change.
See results/1.csv, control.csv, repeat1.csv and comparison1.csv. Speedup
is reference time divided by candidate time. Savings are reference minus
candidate MiB, so negative numbers indicate observed increases.
