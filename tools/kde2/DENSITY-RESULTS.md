# Density optimisation results

The primary measurements come from results/15.csv. The separate repeat is confirm15.csv.
Each time is the median of five warm calls in milliseconds. The speed and memory
columns compare the primary run with 9104063. Positive memory savings mean a
lower peak. The last column flags either run exceeding 120% of an original
7179c4d peak. See comparison15.csv for original and cycle 14 comparisons.

| Scenario | Algorithm | Start ms | Final ms | Repeat ms | Speedup | Heap saved | RSS saved | Over cap |
|---|---|---:|---:|---:|---:|---:|---:|---|
| small | histogram | 0.22 | 0.17 | 0.16 | 1.28× | +0.0% | +0.5% |  |
| small | gaussian | 0.87 | 0.85 | 0.80 | 1.02× | +0.0% | +0.3% |  |
| small | local | 0.77 | 0.60 | 0.63 | 1.28× | +0.3% | -0.6% |  |
| small | regional | 0.98 | 0.68 | 0.72 | 1.44× | +0.4% | +0.5% |  |
| small | knn | 5.94 | 4.89 | 4.99 | 1.21× | +0.5% | +0.6% |  |
| small | manual | 1.41 | 1.10 | 1.15 | 1.28× | +0.6% | -0.5% |  |
| dense | histogram | 0.87 | 0.62 | 0.66 | 1.41× | +0.0% | +0.4% |  |
| dense | gaussian | 6.77 | 6.23 | 6.42 | 1.09× | +0.2% | +0.2% |  |
| dense | local | 6.60 | 4.99 | 4.85 | 1.32× | +4.4% | -3.4% |  |
| dense | regional | 8.66 | 6.13 | 6.02 | 1.41× | +5.8% | +3.5% |  |
| dense | knn | 68.93 | 54.70 | 54.13 | 1.26× | +0.0% | -7.4% |  |
| dense | manual | 12.58 | 8.92 | 9.01 | 1.41× | +2.9% | +1.3% |  |
| sparse | histogram | 1.77 | 1.69 | 1.66 | 1.05× | +0.2% | +0.5% |  |
| sparse | gaussian | 25.41 | 25.03 | 25.20 | 1.02× | +1.3% | +1.2% |  |
| sparse | local | 22.02 | 17.15 | 16.92 | 1.28× | +0.3% | +3.6% |  |
| sparse | regional | 59.75 | 43.64 | 43.77 | 1.37× | +6.1% | +5.9% |  |
| sparse | knn | 96.26 | 76.47 | 77.67 | 1.26× | -1.4% | -0.3% |  |
| sparse | manual | 19.15 | 13.66 | 13.56 | 1.40× | +1.1% | +2.1% |  |
| scalar | histogram | 9.02 | 9.07 | 9.31 | 0.99× | +0.0% | -3.9% |  |
| scalar | gaussian | 28.08 | 30.01 | 29.38 | 0.94× | +0.0% | +0.8% |  |
| scalar | local | 57.75 | 53.64 | 55.58 | 1.08× | +0.0% | -1.2% |  |
| scalar | regional | 98.27 | 91.40 | 91.54 | 1.08× | -0.0% | -0.8% |  |
| scalar | knn | 124.69 | 112.68 | 110.87 | 1.11× | +0.0% | +4.1% |  |
| scalar | manual | 42.36 | 44.45 | 44.79 | 0.95× | +0.0% | -14.9% |  |
| vector | histogram | 30.30 | 30.54 | 30.53 | 0.99× | -0.0% | -0.2% |  |
| vector | gaussian | 174.88 | 172.96 | 172.78 | 1.01× | +0.0% | -4.9% |  |
| vector | local | 301.75 | 295.22 | 292.81 | 1.02× | -2.3% | +17.2% |  |
| vector | regional | 392.50 | 320.32 | 321.44 | 1.23× | +0.0% | -4.3% |  |
| vector | knn | 482.74 | 497.26 | 480.50 | 0.97× | -0.1% | +6.6% |  |
| vector | manual | 260.11 | 319.40 | 321.13 | 0.81× | -0.1% | -22.9% | Primary |
| large | histogram | 10.54 | 6.06 | 6.13 | 1.74× | +9.3% | +5.7% |  |
| large | gaussian | 31.50 | 24.71 | 24.87 | 1.27× | +1.3% | +3.1% |  |
| large | local | 54.71 | 45.18 | 42.86 | 1.21× | +1.5% | +5.8% |  |
| large | regional | 65.70 | 31.90 | 31.74 | 2.06× | +2.2% | +4.7% |  |
| large | knn | 1023.60 | 588.70 | 581.47 | 1.74× | +1.5% | +12.2% |  |
| large | manual | 151.97 | 121.40 | 120.19 | 1.25× | -7.5% | +3.1% |  |
| density10m | histogram | 98.52 | 53.66 | 53.42 | 1.84× | +19.3% | +22.9% |  |
| density10m | gaussian | 142.02 | 83.65 | 83.99 | 1.70× | +35.8% | +32.6% |  |
| density10m | local | 288.61 | 171.30 | 189.38 | 1.68× | +14.2% | +16.1% |  |
| density10m | regional | 325.38 | 158.36 | 159.37 | 2.05× | +19.1% | +19.5% |  |
| scalar10m | histogram | 418.34 | 413.94 | 422.46 | 1.01× | -0.0% | +0.3% |  |
| scalar10m | gaussian | 481.21 | 489.18 | 492.69 | 0.98× | -0.0% | +1.0% |  |
| scalar10m | local | 1096.73 | 1083.96 | 1100.54 | 1.01× | +0.0% | +0.7% |  |
| scalar10m | regional | 1380.41 | 1369.53 | 1387.92 | 1.01× | -0.0% | +2.2% |  |
| vector10m | histogram | 588.24 | 593.55 | 590.42 | 0.99× | +0.0% | -0.6% |  |
| vector10m | gaussian | 637.63 | 630.29 | 635.36 | 1.01× | +0.0% | +6.2% |  |
| vector10m | local | 681.52 | 696.15 | 762.23 | 0.98× | -0.0% | +0.1% |  |
| vector10m | regional | 784.24 | 779.22 | 784.30 | 1.01× | -0.0% | -12.4% |  |

## 100 million particles

Weighted 512 × 512 density, one thread, median of three calls. The fixed-point
sample excludes exact cell edges. All four serialized output digests match.

| Algorithm | Start s | Final s | Speedup | Heap MiB before → after | RSS MiB before → after |
|---|---:|---:|---:|---:|---:|
| histogram | 1.180 | 0.527 | 2.24× | 3976 → 2842 | 5312 → 3670 |
| gaussian | 1.594 | 1.003 | 1.59× | 4769 → 2868 | 6478 → 3667 |
| local | 2.713 | 1.967 | 1.38× | 4089 → 2928 | 5735 → 3668 |
| regional | 2.985 | 1.828 | 1.63× | 3999 → 2902 | 5340 → 3669 |
