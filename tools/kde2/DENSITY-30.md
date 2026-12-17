# Density trials 16–30

From aa96791 through accepted trial 30b on kde2-optimisation. See DENSITY-LOG.md for trial decisions.

Times are median milliseconds. Memory columns show MiB saved in peak R heap and process RSS. Negative savings mean higher measured peaks. Treat differences below 1% as negligible. RSS includes process startup and native allocations and varies between fresh sessions.

|Algorithm|Scenario|Start|End|Speedup|R saved|RSS saved|vs 7179c4d|R saved vs original|RSS saved vs original|
|---|---|---:|---:|---:|---:|---:|---:|---:|---:|
|histogram|small|0.168|0.177|0.95x|-0.1|-1.6|1.25x|-0.4|-0.0|
|gaussian|small|0.849|0.825|1.03x|-0.1|-0.4|1.05x|-0.4|9.0|
|local|small|0.602|0.637|0.95x|0.0|1.6|1.28x|0.2|2.7|
|regional|small|0.685|0.686|1.00x|-0.1|-2.9|1.45x|0.4|9.2|
|knn|small|4.891|4.952|0.99x|0.0|1.3|1.19x|0.7|-1.4|
|manual|small|1.099|1.141|0.96x|-0.1|2.4|1.18x|0.6|2.8|
|histogram|dense|0.617|0.658|0.94x|-0.1|-1.1|1.43x|2.3|2.8|
|gaussian|dense|6.233|6.362|0.98x|-0.1|-15.9|1.07x|2.6|-8.9|
|local|dense|4.995|4.646|1.08x|-0.1|23.5|1.45x|8.8|10.6|
|regional|dense|6.134|6.012|1.02x|-0.1|-11.7|1.73x|12.8|4.0|
|knn|dense|54.702|54.775|1.00x|-0.1|42.3|1.29x|-0.6|17.7|
|manual|dense|8.920|8.750|1.02x|-0.1|-9.9|1.39x|6.5|-0.1|
|histogram|sparse|1.687|1.741|0.97x|-0.1|1.7|1.19x|12.0|14.6|
|gaussian|sparse|25.031|25.482|0.98x|0.0|-4.5|1.11x|3.5|28.0|
|local|sparse|17.147|17.257|0.99x|19.1|19.8|1.29x|20.1|34.1|
|regional|sparse|43.638|42.632|1.02x|-0.1|-4.2|1.39x|19.0|17.7|
|knn|sparse|76.473|76.848|1.00x|0.0|3.7|1.34x|-5.5|7.2|
|manual|sparse|13.662|13.279|1.03x|-0.1|-5.7|1.41x|4.1|16.9|
|histogram|scalar|9.073|9.458|0.96x|-0.1|16.0|0.97x|-0.5|15.9|
|gaussian|scalar|30.012|30.975|0.97x|-0.1|-32.2|0.90x|-0.6|-34.0|
|local|scalar|53.638|54.500|0.98x|-0.1|29.9|1.06x|-0.5|25.7|
|regional|scalar|91.401|91.957|0.99x|-0.1|20.3|1.02x|-0.6|22.9|
|knn|scalar|112.683|112.578|1.00x|-0.1|-65.9|1.11x|-0.7|-4.1|
|manual|scalar|44.453|45.872|0.97x|-0.1|15.3|0.92x|-0.2|-23.8|
|histogram|vector|30.537|31.232|0.98x|0.0|-2.4|1.06x|-14.3|12.9|
|gaussian|vector|172.963|173.678|1.00x|-0.2|67.0|0.56x|-0.8|-27.2|
|local|vector|295.219|302.168|0.98x|0.0|-56.7|1.01x|-7.2|47.7|
|regional|vector|320.317|326.947|0.98x|-0.1|5.8|0.98x|-0.9|110.9|
|knn|vector|497.264|494.039|1.01x|0.0|-16.2|0.83x|28.4|135.8|
|manual|vector|319.400|320.866|1.00x|0.0|103.3|0.74x|-0.6|-11.2|
|histogram|large|6.060|5.877|1.03x|-0.1|-1.4|2.48x|29.8|35.4|
|gaussian|large|24.712|22.767|1.09x|-0.1|12.1|1.60x|19.0|35.7|
|local|large|45.180|43.442|1.04x|23.1|2.3|1.37x|35.3|53.9|
|regional|large|31.896|30.808|1.04x|-0.1|1.9|2.16x|51.4|70.3|
|knn|large|588.700|598.342|0.98x|0.0|1.1|1.80x|20.0|74.7|
|manual|large|121.397|119.016|1.02x|-0.1|8.9|1.19x|30.6|35.5|
|histogram|density10m|53.658|50.287|1.07x|-0.1|-10.4|2.37x|179.9|289.8|
|gaussian|density10m|83.647|62.201|1.34x|0.0|-0.3|2.77x|344.0|467.0|
|local|density10m|171.303|74.226|2.31x|20.5|27.1|4.62x|277.3|282.4|
|regional|density10m|158.364|79.835|1.98x|0.0|-15.7|4.44x|348.8|264.2|
|histogram|scalar10m|413.942|432.813|0.96x|0.0|-0.3|2.93x|5.1|60.1|
|gaussian|scalar10m|489.175|511.941|0.96x|0.0|0.3|2.52x|153.9|150.9|
|local|scalar10m|1083.963|1048.016|1.03x|0.0|-11.7|3.10x|140.6|61.3|
|regional|scalar10m|1369.533|1414.641|0.97x|-0.1|2.1|3.09x|11.0|83.8|
|histogram|vector10m|593.551|593.820|1.00x|-0.1|-93.8|0.98x|-0.1|-105.5|
|gaussian|vector10m|630.294|634.616|0.99x|0.0|-11.0|0.98x|0.0|90.5|
|local|vector10m|696.151|683.388|1.02x|0.0|12.4|0.99x|-0.2|8.4|
|regional|vector10m|779.215|784.004|0.99x|0.0|-18.7|0.99x|-0.1|4.4|

## Supplemental density comparisons with aa96791

Five samples at 10M and three at 100M. The 100M generator avoids exact grid edges. All paired output hashes must match.

|Algorithm|N|Grid|Threads|Start|End|Speedup|R saved|RSS saved|
|---|---:|---:|---:|---:|---:|---:|---:|---:|
|histogram|10M|512|1|54.1|51.2|1.06x|0.0|-1.5|
|histogram|10M|512|2|53.9|51.3|1.05x|0.0|-0.5|
|histogram|10M|512|4|53.4|32.2|1.66x|0.0|-11.4|
|histogram|10M|512|8|54.0|28.3|1.91x|0.0|-1.4|
|histogram|10M|1024|1|784.6|69.1|11.35x|1015.3|1345.6|
|histogram|10M|2048|1|1097.6|144.3|7.60x|1152.7|1380.5|
|gaussian|10M|512|1|84.2|63.3|1.33x|-0.1|-0.1|
|gaussian|10M|512|2|82.3|59.3|1.39x|-0.1|-11.0|
|gaussian|10M|512|4|79.9|56.7|1.41x|-0.1|1.5|
|gaussian|10M|512|8|81.6|57.3|1.42x|-0.1|0.3|
|gaussian|10M|1024|1|1008.6|261.2|3.86x|1073.1|1190.6|
|gaussian|10M|2048|1|2027.3|1099.3|1.84x|436.4|1242.0|
|local|10M|512|1|162.0|72.1|2.25x|20.5|14.7|
|local|10M|512|2|185.8|69.8|2.66x|20.5|-7.0|
|local|10M|512|4|164.2|68.2|2.41x|20.5|25.9|
|local|10M|512|8|169.1|68.4|2.47x|20.5|31.7|
|local|10M|1024|1|2827.8|297.4|9.51x|1421.2|1989.7|
|local|10M|2048|1|3941.9|809.5|4.87x|1050.1|1917.7|
|regional|10M|512|1|160.1|75.3|2.13x|-0.1|-12.5|
|regional|10M|512|2|173.7|73.7|2.36x|-0.1|-15.5|
|regional|10M|512|4|173.4|72.8|2.38x|-0.1|-8.9|
|regional|10M|512|8|156.8|73.9|2.12x|-0.1|-11.5|
|regional|10M|1024|1|2702.2|561.3|4.81x|844.1|1795.2|
|regional|10M|2048|1|3628.4|1121.7|3.23x|430.2|1685.1|
|histogram|100M|512|1|527.4|507.4|1.04x|0.0|2.6|
|gaussian|100M|512|1|1003.4|566.1|1.77x|-0.1|-0.0|
|local|100M|512|1|1966.5|575.6|3.42x|20.5|-2.4|
|regional|100M|512|1|1827.6|601.4|3.04x|0.0|0.5|
