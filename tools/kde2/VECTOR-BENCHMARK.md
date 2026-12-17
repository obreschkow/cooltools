# Vector transport before optimisation

The full 48-case benchmark uses the frozen baseline at 7179c4d and a
fresh build of ceb0aea. See overview.pdf for all three modes and
results/overview.csv for numeric values. Page four checks timing against
a new isolated build of 7179c4d. The original measurements are unchanged.

## Matched vector comparisons

vector-transport.pdf compares two fresh builds. Both use the same
positions, weights and two-column field. The masked version also computes
the selected field for x[,1] > 0.4. Each run uses one thread, a 256 by 256
grid, a warmup, and five timed calls in its own R process. Algorithms 1-5
at 100,000 were also measured in the opposite order. vector-chart.R pools
the ten raw timings for those cases and takes the maximum of the two
peaks. A five-call median can be sensitive to how many calls trigger
garbage collection. Treat small differences cautiously. Results with
very different times between repeats merit further investigation.

Reproduce in the package root with the two isolated libraries and
KDE_RSS set as in AGENTS.md. Use fresh output paths for new measurements.

```sh
Rscript --vanilla tools/kde2/vector-bench.R "$OLDLIB" "$NEWLIB" tools/kde2/results/vector-pairs.csv
Rscript --vanilla tools/kde2/vector-bench.R "$OLDLIB" "$NEWLIB" tools/kde2/results/vector-reverse.csv reverse
Rscript --vanilla tools/kde2/vector-chart.R
KDE_LIB="$NEWLIB" Rscript --vanilla tools/kde2/vector-profile.R
```

## Profile of 10 million particles

results/vector-profile.csv records algorithm, mask, then inclusive Rprof
sample percentages for read.chunk, kde2SelectCells, kde2MomentGridRaw,
smooth.class and kde2BaseGrid. Three calls follow warmup, at 2 ms sampling
intervals. Selection is nested inside read.chunk. These are sampled shares,
not independent measurements of elapsed time.

The main opportunity for both variants is to avoid repeated R slicing.
The first pass through the million-row chunks only needs selection count,
weight extrema and boundary status. A native scan can obtain those without
copying coordinates. The second pass can then accumulate moments directly
from input ranges. Preserve chunk boundaries, first-appearance order, weight
scaling and the distinction between density and moment cell conventions.
Check masked and full outputs separately, including near-edge, cropped,
zero-weight and non-finite inputs. Keep the density-only path unchanged.
