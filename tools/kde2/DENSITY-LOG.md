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
