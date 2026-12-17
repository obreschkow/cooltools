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
