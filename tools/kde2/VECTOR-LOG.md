# Five vector transport trials from 6af3290

The starting implementation is ceb0aea, the original is 7179c4d.
Each build uses an isolated copy, the 240 standard regression checks,
48 single-thread workloads and 64 serialized vector comparisons
(vector-check.R against vcheckStart.txt). comparisonN.csv includes
the original and last accepted build. vfocusN.csv uses vector-focus.R
for 10M uniform weighted particles on a 256 square grid. Columns are
algorithm, mask (0/1), full output digest, median ms, peak R heap and
RSS in MiB, then five time samples. vrepeat files alternate trial and
previous for each case. vprofile files follow vector-profile.R as
documented in VECTOR-BENCHMARK.md. The starting profiles are in
vector-profile.csv and the initial timings in vector-pairs.csv.

## 41. Scan selected rows in place (provisional)

read.chunk consumed 35–49% of profile samples. Replace the first
chunk pass for ordinary vector fields with a read-only scan using
the existing edge guard. The profile fell to 20–32%. Regional on
reversal fell 659 to 574 and 792 to 712 ms, with lower RSS. Row 30
RSS repeated at 500 vs 537 MiB on trial 39. Other masked RSS readings
varied upward despite lower R peaks. Hold for the second-pass change
before committing. All regression tests and 48 workloads ran.

## 42. Direct vector chunks (accepted with 41)

For intact ordinary double columns with identical pixel spacing and
no ambiguous edge, let the moment routine read original columns using
offset and length. Reuse cell IDs in the base grid. Keep legacy chunk
boundaries, edge and cropped paths, and include nonfinite velocities
in density only. Reading chunks disappeared from the focus profile.
Against entry, all eight tests at 10M improved 1.42–1.93x with 125–161
MiB less R heap and 121–316 MiB less RSS. Masked standard cases
confirmed the gains. Full regression suite and 64 comparisons passed.

## 43. Pack vector moments by cell (partial)

Moment accumulation accounted for 37–56% of samples. Pack all nine
moments for each cell together when at least eight particles per cell
amortise unpacking. Unmasked 10M times fell 16–23% relative to 42.
Packing both grids slowed masked calls 1–4%. Drop that variant and
limit unmasked scratch to 6 MiB. Revalidate the retained part in 45.

## 44. Combined base and moment grid (rejected)

After packing, the base grid used 12–19% of samples. Updating counts,
mass, scaled weights and moments together removed that pass but
increased random memory accesses in the hot loop. All eight large
workloads slowed vs 42 by 3–12%. Manual vector RSS exceeded the
cap on row 30. No combined accumulation code retained.

## 45. First regional visits (accepted as 45b)

Track distinct cells in encounter order in a bounded byte array.
Skip subsequent searches after every cell has appeared. On sparse
grids retain unique. The combined experiment 45 lost the unmasked
packing benefit (histogram 310 vs 302 ms on reversal) so reject
packing entirely. vrepeat45 compares 45 and 42. Isolating the regional
change in 45b reduced regional 421/550 to 369/487 ms, with unchanged
algorithms 0–2 varying by 0–3%. All 240 standard and 64 additional
checks passed. The 12 mandatory outputs matched verify0.txt and the
eight paired vector hashes matched the entry build.

Run vector-results.R 45b for paired 10M measurements in vrepeat45b
(45b then ceb0aea in fresh processes, five times each). Measured speedups
1.42–1.78x and RSS savings 124–296 MiB. Heap savings ranged from
negligible to 160 MiB depending on garbage collection. No final case
exceeded either historical cap. Timing for the 100k masked KNN/manual
rows remains variable and slower than the historical medians. Those
algorithms do not use the new direct chunk path. See comparison45b.csv.
