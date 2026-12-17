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

## 32. Regional routing (accepted)

Mark duplicate visits in the existing cell buffer during deposition,
then read first occurrences in row order. 10M four-thread timing was
mixed (77 ms, paired 79 to 69), eight threads 79 to 55 on repeat.
100M 659/613 to 523/415 ms with matching hashes and stable memory
(scaleP32, 31 then 32, four then eight). No extra particle arrays.
customPN-kind.csv uses parallel-grid.R, previous then candidate for
each algorithm and thread count. Kind 1 is concentrated, 2 unweighted,
3 equal and 4 an exact boundary.

## 33. Gaussian routing (accepted)

The Gaussian profile showed binning and convolution. Split out the
global scaled sums in row order within each block. 10M paired medians
62/61 to 46/41 ms at 4/8 threads. Manual transport row 30 RSS
612 MiB repeated at 586 vs 609 on 32, R heap unchanged at 293.5.
Noise files here compare the previous build then candidate.

## 34. Threaded weight extrema (rejected)

Profiling identified the remaining validation pass. Eight threads helped
Gaussian 41 to 36 ms, but the unchanged serial path repeatedly slowed
on this build (serialP34.csv in 33/34/34/33 order). Reverted the trial.
Concentrated controls customP33-1 compare 30b and 33. With one hot band
local rose from 56 to 82 ms at eight threads, regional 56 to 85 at four.

## 35. Band balance (accepted as 35b)

Sample 1024 positions before allocating adaptive routing buffers.
35 reduced concentrated regional 79/76 to 52/53 but Gaussian 42
to 47 regressed at eight threads. Restrict the guard to adaptive calls.
Use serial local deposition below 16M with fewer than six threads after
noisy 4-thread runs reaching 100 ms vs 68 at entry. 35b concentrated
local 78/73 to 50/49 and regional 79/55 to 53/52. The sample is
a heuristic and cannot guarantee balanced work in every block.

## 36. Paired weight extrema (rejected)

Process adjacent values together within each range to shorten the serial
dependency chain from 34. Gaussian at eight threads improved 40 to 36 ms
but local serial increased from 73 to 78 and regional from 81 to 84 ms
on the repeat. The mixed result does not justify extra validation code.

## 37. Smaller adaptive blocks (rejected)

Binning still dominates at eight threads. Reducing block storage to
1.5 MiB increased synchronisation. Repeats slowed local 51 to 58 ms
and regional 53 to 58 ms. Retain 524288 rows.

## 38. Unweighted regional counts (accepted)

Extend the existing private integer grids with a bounded list of
first visits per partition. Merge in partition order. Combined buffers
stay within 16 MiB. Enable above 4M. 10M four/eight threads fell
47/46 to 25/23 ms, confirmed in reverse (unweightedP38, 38 then 35b).
R peak unchanged, RSS rose 9–18 MiB (1–2.3%) for nearly double speed.
All 96 additional checks in parallel-extra.R passed.

## 39. Equal local weights (accepted)

Use ordered mass and count updates without the two scaled grids when
weight extrema coincide. Eight threads 77 to 44 ms, reverse repeat
84 to 43 (equalP39 in 39 then 38 order). Peak R unchanged, RSS up 4 to
16 MiB. Four threads use the same path at 10M as before. 96 additional
checks passed including non-integer constant weights and zero weights.

## 40. Concurrent Gaussian reduction (rejected)

Run the ordered weight accumulator as one extra routing task within
the same concurrency limit. 4/8 threads slowed 46/40 to 77/72 ms in
paired runs. Manual vector RSS hit 609 MiB. Retain the previous build
and the separate ordered accumulation stage.

## Final checks

Run parallel-report.R 39 for PARALLEL-40.md. gridFinalP compares
30b then 39, scaleFinalP compares 39 then 30b. Reverse files swap
order. At 100M the local speedup was 1.13x and 1.16x on reversal,
less than the 1.52x in cycle 31. At 10M regional four threads
72 to 76 ms tied at 76 on reversal. Local four threads 67 to 68
reversed 69 to 68. Eight threads regional 70 to 60 repeated 72
to 60. Local eight threads 70 to 66 repeated 68 to 66.
The 240 regression checks, 72 parallel checks, 96 additional
comparisons, 16 histogram routing checks and 12 original 10M
hash comparisons passed. No final 48-case peak exceeded the cap.
The original suite runs at one thread. Supplemental threaded results
compare against 7b46ddb at matching concurrency. No 7179c4d threaded
baseline is assumed. Recheck CSV files prefix rows with build IDs.

The single-thread histogram scalar recheck tied near 9.3 ms, though
RSS varied (405/420 vs 385/382 MiB at the same R peak). The transport
implementation is unchanged. Serial local density at 10M ranged
72–73 ms vs 71–77 ms. Keep monitoring process peaks across fresh runs.
