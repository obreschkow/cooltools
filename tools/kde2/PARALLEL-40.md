# Parallel density trials 31–40

Start 7b46ddb, final accepted trial 39. Measurements use matched thread counts. Runtime columns are median milliseconds. Memory columns are MiB saved in peak R heap and process RSS. Negative savings indicate higher observed memory use.

## Weighted density, 512²

|Particles|Algorithm|Threads|Start|End|Speedup|R saved|RSS saved|
|---|---|---:|---:|---:|---:|---:|---:|
|10M|gaussian|4|58.79|45.29|1.30x|0.0|-2.6|
|10M|gaussian|8|57.47|40.45|1.42x|0.0|2.1|
|10M|local|4|66.62|68.30|0.98x|0.0|4.7|
|10M|local|8|69.94|65.91|1.06x|0.0|1.8|
|10M|regional|4|71.56|75.64|0.95x|0.0|0.2|
|10M|regional|8|69.90|59.89|1.17x|0.0|7.7|
|100M|gaussian|8|552.96|377.37|1.47x|0.0|-1.1|
|100M|local|8|572.25|505.01|1.13x|0.0|2.7|
|100M|regional|8|609.31|412.80|1.48x|0.0|-0.4|

Five samples for 10M and three for 100M. The latter generator avoids exact boundaries. See PARALLEL-LOG.md for repeats and thresholds.

## Standard single-thread suite

|Algorithm|Scenario|Start|End|Speedup|R saved|RSS saved|Speedup vs 7179c4d|R saved vs original|RSS saved vs original|
|---|---|---:|---:|---:|---:|---:|---:|---:|---:|
|histogram|small|0.177|0.183|0.97x|0.0|-1.6|1.21x|-0.4|-1.7|
|gaussian|small|0.825|0.822|1.00x|0.0|2.5|1.05x|-0.4|11.6|
|local|small|0.637|0.642|0.99x|0.0|-0.5|1.27x|0.2|2.2|
|regional|small|0.686|0.732|0.94x|0.0|0.2|1.36x|0.4|9.4|
|knn|small|4.952|5.355|0.92x|0.0|-0.7|1.10x|0.7|-2.1|
|manual|small|1.141|1.178|0.97x|0.0|-2.7|1.14x|0.6|0.1|
|histogram|dense|0.658|0.661|1.00x|0.0|-0.1|1.42x|2.3|2.7|
|gaussian|dense|6.362|6.953|0.91x|0.0|-11.0|0.98x|2.6|-19.9|
|local|dense|4.646|4.959|0.94x|0.0|1.6|1.36x|8.8|12.2|
|regional|dense|6.012|6.145|0.98x|0.0|2.3|1.69x|12.8|6.3|
|knn|dense|54.775|57.425|0.95x|0.0|-7.0|1.23x|-0.6|10.7|
|manual|dense|8.750|8.931|0.98x|0.0|8.0|1.36x|6.5|7.9|
|histogram|sparse|1.741|1.727|1.01x|0.0|0.2|1.20x|12.0|14.8|
|gaussian|sparse|25.482|26.334|0.97x|0.0|0.5|1.07x|3.5|28.4|
|local|sparse|17.257|18.124|0.95x|0.0|-0.5|1.23x|20.1|33.6|
|regional|sparse|42.632|43.577|0.98x|0.0|-11.1|1.36x|19.0|6.6|
|knn|sparse|76.848|80.209|0.96x|0.0|0.1|1.28x|-5.5|7.2|
|manual|sparse|13.279|14.122|0.94x|0.0|2.9|1.33x|4.1|19.8|
|histogram|scalar|9.458|10.362|0.91x|0.0|-21.1|0.88x|-0.5|-5.2|
|gaussian|scalar|30.975|30.356|1.02x|0.0|2.1|0.92x|-0.6|-31.9|
|local|scalar|54.500|57.628|0.95x|0.0|-35.9|1.01x|-0.5|-10.2|
|regional|scalar|91.957|96.354|0.95x|0.0|-39.0|0.97x|-0.6|-16.1|
|knn|scalar|112.578|114.859|0.98x|0.0|40.7|1.09x|-0.7|36.6|
|manual|scalar|45.872|44.463|1.03x|0.0|28.0|0.95x|-0.2|4.2|
|histogram|vector|31.232|31.724|0.98x|0.0|-94.5|1.04x|-14.3|-81.5|
|gaussian|vector|173.678|178.533|0.97x|0.0|-15.5|0.54x|-0.8|-42.6|
|local|vector|302.168|293.768|1.03x|0.0|53.5|1.04x|-7.2|101.2|
|regional|vector|326.947|325.317|1.01x|0.0|5.1|0.98x|-0.9|116.0|
|knn|vector|494.039|493.113|1.00x|0.0|-19.5|0.83x|28.4|116.3|
|manual|vector|320.866|322.661|0.99x|0.0|-11.9|0.73x|-0.6|-23.1|
|histogram|large|5.877|5.864|1.00x|0.0|-2.6|2.48x|29.8|32.8|
|gaussian|large|22.767|23.058|0.99x|0.0|-2.2|1.58x|19.0|33.5|
|local|large|43.442|43.936|0.99x|0.0|4.2|1.35x|35.3|58.1|
|regional|large|30.808|31.675|0.97x|0.0|-9.0|2.11x|51.4|61.3|
|knn|large|598.342|590.143|1.01x|0.0|-1.2|1.83x|20.0|73.5|
|manual|large|119.016|120.015|0.99x|0.0|-1.4|1.18x|30.6|34.1|
|histogram|density10m|50.287|50.832|0.99x|0.0|8.1|2.35x|179.9|297.8|
|gaussian|density10m|62.201|62.184|1.00x|0.0|-1.0|2.77x|344.0|466.0|
|local|density10m|74.226|79.165|0.94x|0.0|-0.8|4.33x|277.3|281.5|
|regional|density10m|79.835|80.167|1.00x|0.0|-3.6|4.43x|348.8|260.6|
|histogram|scalar10m|432.813|453.879|0.95x|0.0|-3.4|2.79x|5.1|56.7|
|gaussian|scalar10m|511.941|520.170|0.98x|0.0|0.3|2.48x|153.9|151.2|
|local|scalar10m|1048.016|1106.171|0.95x|0.0|-6.1|2.94x|140.6|55.2|
|regional|scalar10m|1414.641|1423.013|0.99x|0.0|0.2|3.07x|11.0|84.0|
|histogram|vector10m|593.820|599.672|0.99x|0.0|94.7|0.97x|-0.1|-10.8|
|gaussian|vector10m|634.616|637.261|1.00x|0.0|-94.2|0.98x|0.0|-3.8|
|local|vector10m|683.388|675.053|1.01x|0.0|-13.1|1.00x|-0.2|-4.6|
|regional|vector10m|784.004|776.100|1.01x|0.0|116.6|1.00x|-0.1|121.0|
