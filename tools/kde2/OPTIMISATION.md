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

## Cycle 2 — skip redundant transport slicing (rejected)

Profile1 showed read.chunk at 62.8% of histogram scalar samples on 512.
Trial used x directly for whole two-column chunks and skipped k[z$s] and
xx[z$s,] whenever every row survived. All 100 checks passed. It sped up
vector10m histogram from 588 to 496 ms but increased peak R heap by 2.6 MiB.
At 100k vector Gaussian the R high-water estimate rose from 288.1 to 312.8
MiB on both attempts. Less copying does not guarantee lower GC high-water
marks. Reverted. See results/2.csv, comparison2.csv and repeat2.csv.

## Cycle 3 — full selection in density calls

After reverting, sampled three calls each for histogram and regional with the
density10m seed (results/density1.txt). R-level kde2 self time was 45% and
32% respectively. Regional allocated a full copy of both coordinate columns
and all density paths copied selected weights, even for an identity selection.
Trial retains the original data when fused selection keeps every row.

Rejected after all 100 checks passed. The 10M regional R heap fell by 226 MiB
against cycle 1 but histogram at 1,000,001 rows went from 224.8 to 225.9 MiB
twice. Dense knn also increased 0.2 MiB. See results/3.csv, comparison3.csv
and repeat3.csv. Avoid blanket identity-subset changes across all algorithms.

### Reassessment under revised memory policy

Cycle 2 still rejected. The repeated 8.6% Gaussian vector heap increase
did not come with a sufficient speedup. Cycle 3 restored and accepted.
The two small heap differences are below 1%. On density10m peak R heap
fell by 76–226 MiB vs cycle 1. Independent regional medians were slower
than historical, but lower than cycle 1. Paired same-input runs on 10M
confirmed bitwise equality for all four algorithms. The compiled trial was
faster for all four (compiled3.txt). The exploratory JIT run (paired3.txt)
included compilation and briefly overlapped the compiled test, so treat the
paired diagnostics as supplementary. The separate full and repeat sweeps
were serial. Retain the cumulative baseline cap for all future cycles.

## Cycle 4 — mass-only density grid (accepted)

Cycle 3 profile showed kde2BaseGrid accounting for 24% of 10M histogram
samples. Replaced its use for histogram and Gaussian density with a single
mass matrix, retaining input order. All 100 checks passed. Results in 4.csv,
comparison4.csv and repeat4.csv. Histogram density10m fell from 113 to
104 ms (repeat 98), Gaussian from 164 to 156 ms (repeat 141). All 48
primary peaks were within the original cap. No extra dependencies.
The 100M stress test uses uniform half-step coordinates, so it excludes the
near-edge fallback. Each file scale<cycle>-<algorithm>.csv contains three
timings and a serialized output digest after one warm-up. Identical output
digests across baseline, cycle 3 and cycle 4. Histogram fell from 1.329 to
1.108 s and RSS from 6073 to 5310 MiB. The cycle 4 regional stress test
overlapped a short profile at the end. Cycle 3 regional used the identical
code path and ran in 2.234 s vs 4.120 s originally.

## Cycle 5 — reuse the regional maximum

See density4.txt and weight-scans.txt. Ten repetitions of the old double
maximum and finite scan on 10M weights took 254 ms vs 55 ms for one max
and a scalar check. Negative weights are already rejected. Compute max once
after selection, reuse for scaling, and avoid a per-particle logical array
when assessing finiteness. All 100 checks and three additional edge checks
passed. The 12 mandatory complete serialized outputs matched the original
build (verify0.txt and verify5.txt). Weighted regional density10m took 325
and 307 ms vs 380 and 373 ms in cycle 4. See 5.csv, comparison5.csv and
repeat5.csv. The first 100M run took 3.075 s vs 2.254 s on cycle 4 so we
reran in 4/5/5/4 order with identical data and fresh processes.

Accepted. Matched 100M repeats took 3.262 and 3.231 s in cycle 4 vs
3.029 and 3.064 s in cycle 5. RSS dropped about 380 MiB. The change in
machine speed across the session is larger than this improvement.
All 100M digests agreed per algorithm. The final primary sweep met the
cumulative peak cap across 48 cases. Masked vector Gaussian 100k took
175 ms vs 97 historically and 166 on the fresh control. Vector histogram
100k heap was 5.6% above historical on both trial and unchanged control.
There is no accepted code change in the masked vector fast path.
Treat its measured differences as unresolved variation, not gains.

Stopped after five trials. The next substantial opportunity is to avoid
transport chunk copies with native read-only views, preserving the global
edge decision, per-chunk reductions and class order. Test real simulation
distributions, cropped windows and high edge occupancy before generalising
the synthetic 100M results. Keep the rejected copy shortcut out of that work.

## Density series starting at 9104063

The 100M stress test now includes Gaussian and local density. Files
scale5new-0 through scale5new-3 record the starting build. Each cycle
runs the 100 frozen checks, three edge checks and 72 differential density
checks (density-check.R against results/check5.txt). Compare full CSVs
against baseline.csv and the previous accepted build in comparisonN.csv.
The supplementary pairN-build CSV columns are algorithm, digest, median
milliseconds and five single-thread timings. These runs use identical
seeds across builds. No extra dependencies.

### 6. Weight validation

Five 10M validation passes took 172 ms with the original chunk slices and
31 ms using base min. Use the latter for double density weights, keeping
the original missing-value behaviour and transport path. All 175 checks
passed and all 48 cases were measured. Histogram density10m fell from
98.5 to 81.0 ms with 30 MiB less R heap and 151 MiB less RSS.
Accepted after paired validation (104 to 81 ms histogram, all digests equal).

### 7. Fixed-grid traversal (accepted)

density6.txt shows selection and mass gridding using 55% of histogram
samples together. Combine these passes into one for dense fixed grids.
Keep the original edge path and cropped weighted Gaussian bandwidth.
All 175 checks and 48 cases passed. Paired 10M histogram 84 to 59 ms,
Gaussian 127 to 105 ms. Peak R heap dropped another 73 MiB on each.

### 8. Local grids (accepted)

Extend the same traversal to accumulate local effective counts. All 175
checks passed. 10M local fell from 259 to 218 ms (234 repeat), saving
109 MiB heap and 94 MiB RSS. Paired calls improved 268 to 243 ms.
The untouched manual vector path exceeded the original RSS by 20.7% once,
but repeated at 559 MiB (+11.8%) with the same 293.4 MiB heap in both
runs and cycle 7. Retained both raw sweeps, including the outlier.

### 9. Regional streaming and first occurrences (accepted)

Base gridding and class ordering consumed roughly half the previous regional
samples. Track only the first visit to each grid cell. All 175 checks passed.
Regional 10M 310 to 232 ms with another 78 MiB heap and 76 MiB RSS saved.
The paired regional timing also improved in both process orders. Local's
apparent slowdown reversed in the reverse-order runs (221 to 205 ms).

### 10. Gaussian effective count (accepted)

Five scaled R weight reductions took 262 ms at 10M. Accumulate both
sums in order with rounded double squares and long double accumulators,
retaining the R path for nonfinite scale. Nine direct sum comparisons
passed alongside all 175 checks. Paired 109 to 92 ms and 153 MiB less
heap. Manual vector again varied across the cap (603 then 596 MiB;
unchanged heap on both) on a path which does not use Gaussian weight sums.
The long-double checks here were on macOS arm64. Retest on other ABIs.

### 11. Parallel unweighted counts (accepted)

Binning represented 56% of histogram samples in density10. Use
RcppParallel partitions with at most 16 MiB total integer scratch space
for well-populated unweighted grids. Do not reorder floating sums or regional
first occurrences. The 48-case single-thread matrix passed the peak cap,
and all 184 checks passed. Matched 4-thread 10M unweighted histogram,
Gaussian and local times fell from 34.9/37.9/50.1 to 9.9/12.8/25.3 ms.
Identical output digests and R heaps at one and four threads. Column order
in unweighted*.csv is algorithm, threads, digest, seconds, heap and RSS MiB,
then five raw timings in seconds. Single-thread histogram 33.6 vs 35.1 ms
needs rechecking alongside the final build.

### 12. Adaptive bandwidth quantisation (accepted)

adaptive11.txt showed pmin/pmax, log2 and which allocating overlapping
vectors. Quantise double density bandwidths into a single vector. Six
rounding tests including half-step neighbours passed, as did the previous
184 checks. Paired 1M regional 43.7 to 38.3 ms and manual 87.1 to 77.6 ms.
KNN near neutral. Local varied (195 to 223 ms in the main 10M sweep,
219 to 205 ms in the reverse run). Cumulative peaks below the cap.

### 13. Automatic convolution selection (accepted)

In adaptive12.txt smooth.class represented 36% of regional time, including
repeated reference scans. Count nonzero density cells once without a
logical grid. Keep the backend heuristic, EBImage kernels, FFT and stamping
unchanged. All 190 checks passed. 1M local and regional paired times fell
from 51/38 to 45/34 ms. All primary peaks within the cumulative limit.

## Pause requested during cycle 14

Resume on kde2-optimisation. HEAD 571e85b includes cycles 6–12. Cycle 13
passed and remains in the working tree because automatic approval review
hit its usage limit on the commit. Commit the cycle 13 changes separately
before applying cycle 14. Do not move or delete files in Dropbox during
experiments. Use temporary copies and stage specific files.

Cycle 14 is experimental, preserved in resume/cycle14.patch. Apply it only
to a copy of the package for testing. Leaf order self-queries reuse the
existing Nabo buckets. The private header's new override triggered clang
inconsistent-missing-override warnings on two adjacent knn declarations.
Use consistent virtual declarations before final validation. Check
resume/cycle14.log and results/14.csv for progress. Treat partial files as
incomplete. Rebuild and rerun all 48 cases to fresh paths if interrupted,
plus density-check.R, edges.R, weight-check.R, rounding.R and the standard
test. Compare with cycle 13 and original. No acceptance decision yet.
Cycle 15 remains open (manual bandwidth grouping). Then rerun scaling.R
for 0:3, verify-large.R and final reporting. Baseline and fixtures unchanged.

The primary cycle 14 sweep completed all 48 rows before the pause. Check supplementary pair14 files for completeness.

### 14. Leaf-ordered KNN queries (accepted on resumption)

Cycle 13 was committed as a075c9f. The 14b build uses consistent virtual
declarations and compiled without the override warning. The existing Nabo
tree already contains a permutation in its leaf buckets. Read that order
directly, then write each distance to its input position. No new sort,
tree, permutation, external library or change to the neighbour metric.
The original 14 and rebuilt 14b 48-case sweeps and 190 checks completed.
Paired 1M KNN 1513 to 677 ms and 1091 to 591 ms on repeat. Both digests
agreed. KNN 1M peak heap unchanged vs 13, RSS up 1.9 MiB (<1%).

Manual vector RSS crossed the cap in both sweeps (614 and 611 MiB).
The same untouched case on unmodified 7179c4d measured 616 MiB in
confirm0.csv, and 14b repeated at 513 MiB in confirm14b.csv vs the
historical 500 MiB. All readings retained. The original patch under
resume/ is historical only and should not be reapplied.

### 15. Compact bandwidth grouping (accepted)

The 14b adaptive profile identified repeated particle hashing and vector
allocations. Replace unique and match on ordinary integral class ranges
with a lookup table of at most 4096 entries. Retain first occurrence order
and the generic fallback. Reuse sigma for intact density selections.
All 190 existing checks plus ten class checks passed. See comparison15.csv
and the independent full sweep confirm15.csv. Paired manual density 1M
64.5 to 55.2 ms, KNN 591 to 584 ms, both output digests identical.
Manual 1M R heap increased 15 MiB from cycle 14b, still 31 MiB below the
original baseline. The peak limit is cumulative vs 7179c4d.

Manual masked vector (100k) measured 614.9 MiB RSS in the first sweep
(+22.9% vs original) and 532.3 MiB on repeat. The 48-case repeat passed
the cap. No accepted grouping changes affect this transport case.
Independent manual vector diagnostics under variable load measured
536/765 ms on 9104063 and 1008/796 ms on cycle 15. RSS was 653–683
and 672–689 MiB respectively. In a shared process alternating the two
functions, medians were 665 vs 663 ms, and complete results identical.
The native functions in this case are unchanged. Report this variation
rather than claiming a universal timing or memory guarantee.

Final 100M density results and both 48-case sweeps are in DENSITY-RESULTS.md.
All 12 mandatory output digests and all four 100M digests matched the
reference builds. The unweighted one- and four-thread digests matched
the pre-parallel cycle 10 build. No extra dependencies. The existing
RcppParallel and Nabo libraries support the required traversal and exact
ordering. Alternative FFT implementations would require new numerical
validation, and FFT ordering was left unchanged.

The ten-cycle series 6–15 is complete. The pause notes above are historical.
For future work test realistic nonuniform simulation subsets with many
cropped particles, exact edges and extreme dynamic range. Avoid assuming
weighted parallel reductions preserve sequential floating-point sums.
