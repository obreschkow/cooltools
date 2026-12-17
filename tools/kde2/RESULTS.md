# Cumulative kde2 measurements

Cycle 5 full sweep against the original 48 cases. Times are median milliseconds.
 Speedup is original divided by final. Positive memory savings mean a lower peak.
 Rows include noise and unchanged paths. Consult OPTIMISATION.md and the raw
 control and repeat CSVs before interpreting differences.

| Scenario | Algorithm | Original ms | Final ms | Speedup | R heap saved | RSS saved |
|---|---|---:|---:|---:|---:|---:|
| small | histogram | 0.22 | 0.22 | 1.03× | -0.2% | +0.0% |
| small | gaussian | 0.86 | 0.87 | 0.99× | -0.2% | +2.4% |
| small | local | 0.81 | 0.77 | 1.05× | -0.2% | +0.9% |
| small | regional | 1.00 | 0.98 | 1.01× | -0.2% | +2.9% |
| small | knn | 5.90 | 5.94 | 0.99× | -0.1% | -1.4% |
| small | manual | 1.34 | 1.41 | 0.95× | -0.2% | +0.6% |
| dense | histogram | 0.94 | 0.87 | 1.08× | +1.5% | +0.8% |
| dense | gaussian | 6.81 | 6.77 | 1.01× | +1.1% | +1.6% |
| dense | local | 6.73 | 6.60 | 1.02× | -0.2% | -0.1% |
| dense | regional | 10.39 | 8.66 | 1.20× | +0.2% | +0.7% |
| dense | knn | 70.39 | 68.93 | 1.02× | -0.3% | +1.2% |
| dense | manual | 12.16 | 12.58 | 0.97× | +0.1% | +1.3% |
| sparse | histogram | 2.07 | 1.77 | 1.17× | +6.5% | +3.1% |
| sparse | gaussian | 28.22 | 25.41 | 1.11× | +0.1% | +5.7% |
| sparse | local | 22.31 | 22.02 | 1.01× | +0.1% | -0.3% |
| sparse | regional | 59.32 | 59.75 | 0.99× | +1.1% | -1.0% |
| sparse | knn | 103.00 | 96.26 | 1.07× | -0.5% | +1.0% |
| sparse | manual | 18.73 | 19.15 | 0.98× | +0.5% | +3.1% |
| scalar | histogram | 9.14 | 9.02 | 1.01× | -0.2% | +3.8% |
| scalar | gaussian | 28.02 | 28.08 | 1.00× | -0.2% | -1.3% |
| scalar | local | 58.04 | 57.75 | 1.01× | -0.2% | +0.3% |
| scalar | regional | 93.88 | 98.27 | 0.96× | -0.2% | +1.4% |
| scalar | knn | 125.20 | 124.69 | 1.00× | -0.2% | +8.8% |
| scalar | manual | 42.29 | 42.36 | 1.00× | -0.0% | +5.2% |
| vector | histogram | 32.98 | 30.30 | 1.09× | -5.6% | +3.3% |
| vector | gaussian | 96.78 | 174.88 | 0.55× | -0.2% | -13.3% |
| vector | local | 305.08 | 301.75 | 1.01× | +0.0% | -0.1% |
| vector | regional | 319.90 | 392.50 | 0.82× | -0.2% | +20.1% |
| vector | knn | 411.51 | 482.74 | 0.85× | +8.8% | +17.5% |
| vector | manual | 236.03 | 260.11 | 0.91× | -0.1% | -0.0% |
| large | histogram | 14.56 | 10.54 | 1.38× | +4.4% | +3.4% |
| large | gaussian | 36.51 | 31.50 | 1.16× | +5.3% | +1.6% |
| large | local | 59.46 | 54.71 | 1.09× | +2.6% | +4.5% |
| large | regional | 66.68 | 65.70 | 1.01× | +14.5% | +9.1% |
| large | knn | 1077.86 | 1023.60 | 1.05× | +3.8% | -1.1% |
| large | manual | 141.41 | 151.97 | 0.93× | +13.8% | +1.1% |
| density10m | histogram | 119.43 | 98.52 | 1.21× | +12.4% | +6.9% |
| density10m | gaussian | 172.19 | 142.02 | 1.21× | +10.9% | +7.3% |
| density10m | local | 342.97 | 288.61 | 1.19× | +20.5% | +7.4% |
| density10m | regional | 354.77 | 325.38 | 1.09× | +26.0% | +6.9% |
| scalar10m | histogram | 1268.42 | 418.34 | 3.03× | +0.6% | +4.2% |
| scalar10m | gaussian | 1292.23 | 481.21 | 2.69× | +15.1% | +9.1% |
| scalar10m | local | 3246.72 | 1096.73 | 2.96× | +13.9% | +4.1% |
| scalar10m | regional | 4365.04 | 1380.41 | 3.16× | +1.1% | +3.0% |
| vector10m | histogram | 580.80 | 588.24 | 0.99× | +0.0% | -0.1% |
| vector10m | gaussian | 624.01 | 637.63 | 0.98× | +0.0% | -0.1% |
| vector10m | local | 673.72 | 681.52 | 0.99× | +0.0% | -0.3% |
| vector10m | regional | 774.72 | 784.24 | 0.99× | +0.0% | +12.1% |
