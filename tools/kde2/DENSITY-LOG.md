# Density experiments starting at aa96791

Cycles 16–30 use the original 48 cases (results/N.csv), previous and original
comparisons (comparisonN.csv), profiling, and supplemental workload probes.
The frozen 7179c4d baseline and fixtures are unchanged. All compiled trials
run in isolated copies, with 200 checks plus 40 edge comparisons starting
at 16. See grid-bench.R for large grids and threading. Its CSV columns
are algorithm, grid width, threads, N, output digest, median ms, peak R
heap and RSS MiB, then five raw times in ms. Results grids15.csv and
largegrid15.csv are the starting controls. Noise files repeat the suspect
case for aa96791 then the trial. Paired files give algorithm, digest,
median and five raw times in ms.

## 16. Truncating cell indices (rejected)

Selection and deposition dominated the starting histogram profile.
Testing both neighbouring edges after truncating nonnegative coordinates
preserved all results but cost 59 vs 54 ms for histogram and was slower
on the paired run as well. Restored the existing rounding guard.

## 17. Direct fixed density at boundaries (accepted)

At 1024 squared, griddata took 97% of histogram samples, mostly grouping.
Reuse the existing right-closed C++ edge path for ordinary fixed density.
Retain generic reductions where the original grouping behaviour differs.
10M histogram dropped from 785 to 74 ms at 1024 and 1098 to 155 ms
at 2048. Both digests matched. The unchanged manual vector row 30
showed the known RSS outlier (614 vs 500 MiB) and repeated at 509 MiB.

## 18. Reuse right-closed indices for local smoothing (accepted)

Apply the measured edge bottleneck to the four local grids, preserving
separate rounding of squared weights. All 240 checks passed. 1024 and 2048
medians fell from 2828/3942 to 325/858 ms with identical digests and lower
peaks. On unaffected 512 inputs paired timings varied in both directions
(172 to 189, reversed 184 to 171). No new peak breach.

## 19. Regional edge gridding (accepted)

Reuse right-closed indices for weighted regional base grids, but compute
bandwidth assignments on the original floor convention. All 240 checks
passed. 1024 fell from 2702 to 618 ms, and 2048 from 3628 to 1792
(repeat 1859). At 2048 heap rose 11.9%, justified by the repeated
near-doubling in speed and reduced RSS. The 512 paired result differed
by 1%. The 2048 profile still spent 60% in griddata for class deposition.

## 20. Class-at-a-time edge accumulation (accepted)

The previous 2048 profile identified repeated ordering when the 128 MiB
class-grid limit was exceeded. Use the selected right-closed indices for
each class. 2048 regional 1792 to 1134 ms, heap 2546 to 1845 MiB and
RSS 3637 to 2368 MiB. 1024 and 2048 digests unchanged. 240 checks passed.

## 21. Cache-local weighted cells (accepted)

Keep four moments together in a temporary array capped at 16 MiB for
dense adaptive calls. Bin order and arithmetic stay unchanged. At 100M
the matched previous vs trial medians were 1.383 to 0.632 seconds (local)
and 1.539 to 0.669 seconds (regional), with identical digests and less than
1% difference in either peak. 10M paired improvements 159 to 78 and
168 to 84 ms. All 240 checks passed. Manual vector (unaffected) hit 616
MiB twice. Alternating 21/20/20/21 returned 598/599/500/574 MiB at an
identical 293.5 MiB R heap. See pairednoise21.csv.

## 22. Weight range in one traversal (accepted)

Avoid the separate validation and scale scans on dense inputs. Fall back
to R validation for negative or missing values. Paired 10M Gaussian
82 to 77 ms, local 82 to 73, regional 81 to 74. Histogram unchanged.
240 checks passed. Row 30 RSS repeated at 592 vs 590 MiB control.

## 23. Gaussian weight sums during deposition (accepted)

Incorporate ordered scaled sums into weighted Gaussian gridding and
reuse the same rounding helper on fallback. 10M 77 to 61 ms (paired
76 to 62), no change in peaks. 240 checks passed. Manual vector row
repeated at 503 MiB RSS. threads23.csv is the pre-parallel control.

## 24. Parallel cell projection (rejected)

Project blocks of 262144 indices with RcppParallel and commit weighted
deposits serially. Digests matched at all four thread counts. The serial
scatter and scheduling consumed the expected gains. 4-thread histogram
slowed 54 to 65 ms and 64 to 69 on reverse-order repeat. Some 8-thread
gains did not justify the inconsistency at lower thread counts. All 240
checks and 48 benchmarks ran; this code was confined to the scratch build.

## 25. Parallel column bands (rejected)

Each thread owned a range of destination columns and filtered all y
coordinates. Exact results but too much redundant work. 10M weighted
histogram 90–101 ms at 2–8 threads vs 54 ms serial. 240 checks passed.

## 26. Stable parallel routing (accepted)

Project consecutive input segments into 524288-row blocks. Route to
disjoint destination bands and read producer segments in order. The
existing RcppParallel runtime avoids a new scheduler. Scratch space is
about 6 MiB. Enabled only for weighted histogram with at least 1M
particles and four requested threads. 10M four-thread 54 to 36 ms and
eight-thread 54 to 33 ms, repeated at 36/33. Single-thread unchanged.
All 240 checks passed, plus 16 matched runs (routing.R) covering partial
blocks, crop, concentrated particles and an edge in the last block.

## 27. Local effective count (accepted)

Profiling showed pmax at 24% of local self time. Compute the same
two divisions and squared ratio in one compiled pass. All 240 checks
and 48 workloads passed. Large local improved 45 to 42 ms, with a
separate 1M repeat of 51 to 41 ms (local27.csv in 27,26 order).
10M 512 timing flat, R peak down 20.6 MiB. Same output hashes at
1024 and 2048, saving 118 and 116 MiB of R heap respectively.

## 28. Sparse local convolution input (rejected)

The profile still showed matrix construction and native calls.
Gathering the positive cells in C++ and passing support to the
backend selector passed 240 checks and 48 benchmarks. The 1M pair
slowed from 38.6 to 41.5 ms and tied on repetition. The 2048 gain
shrank from 11% to 2% on reversal (repeat28.csv, 28 then 27).
Insufficient benefit for another helper and branch.

## 29. Planar Nabo distance loop (rejected)

The query took 359 of 520 ms for 1M points with k=6. Unrolling
two coordinates in the existing Nabo bucket loop passed 240 checks
and 48 benchmarks but tied at 583 vs 581 ms, then lost 600 vs 586
in reverse order (repeat29.csv). Kept the generic loop.

## 30. Constant manual bandwidth and final validation (accepted as 30b)

The manual profile shows substantial allocation alongside FFT filtering.
A single supplied sigma creates identical classes. Keep it scalar after
cropping and deposit into one mass grid, retaining the manual bandwidth
quantisation and filtering rules. At 10M, constant.R gave 188 to 82 ms
(185 to 81 on reversal), 790 to 534 MiB R peak and 1174 to 855 MiB RSS.
The final build repeated at 82 ms. All four serialized output checksums
match. The script also checks scalar vs repeated values on 18 cropped
weighted and unweighted inputs. Particle-specific sigma remains supported.

Initial candidate 30 was held back. Manual vector RSS of 602 MiB repeated
at 600 and 496 (293.5 MiB R heap throughout). The 100M serial histogram
lost about 2% in both orders (scaleABBA30 is 15/30/30/15). Computing
unused weight extrema in trial 22 was avoidable. Corrected this in 30b
by using validation alone for histogram. At 100M it now takes 507 vs
527 ms and 502 vs 532 ms on reversal. The 10M pair was 51 vs 55 ms.
Initial30 files preserve supplemental runs prior to correction.

Both builds completed all 240 checks and 48 cases. Final30 supplements
for 30b match all 12 original 10M hashes, all 24 starting grid/thread
hashes and all four starting and earlier 100M hashes. All 16 routing
checks passed. No final case exceeds either original peak by 20%.
See DENSITY-30.md, generated with Rscript tools/kde2/density-final.R 30b.
Recheck files prefix standard benchmark rows with the trial identifier.

Rechecks for 30b/15/30b found large KNN at 586/592/592 ms.
Local vector RSS repeated at 618/507/507 MiB. Regional 10M RSS
was 847/836/852 MiB with more than twice the speed. For rows 1,3,7,
batch30b.csv uses run.R through its warmup, then nine batches of 100
calls separated by gc(), recording version, row, median ms per call
and nine samples. Local small and histogram dense overlapped or improved
in ABBA order. Small histogram cost about one extra microsecond per call.
