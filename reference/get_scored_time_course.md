# Get Scored Time Course

Returns the complete time course containing all anomaly scores,
regardless of threshold.

## Usage

``` r
get_scored_time_course(object)

# S4 method for class 'DiagnosticEngine'
get_scored_time_course(object)
```

## Arguments

- object:

  A DiagnosticEngine object.

## Value

A `data.frame` containing the ingested time course appended with the
numeric `anomaly_score` column for every observation. Returns an empty
`data.frame` with a warning if
[`extract_anomalies()`](https://joelrmath.github.io/isoRouting/reference/extract_anomalies.md)
has not been run.

## Examples

``` r
set.seed(42)
df <- data.frame(
  timestamp = seq.POSIXt(as.POSIXct("2025-01-01 00:00:00", tz = "UTC"),
                         by = "hour", length.out = 100),
  x1 = rnorm(100), x2 = rnorm(100)
)
df$x1[85:92] <- df$x1[85:92] + 8
df$x1[93:100] <- df$x1[93:100] - 8
cfg <- tempfile(fileext = ".yaml")
yaml::write_yaml(list(
  ntrees = 20, sample_size = 32, temporal_window_hours = 2,
  anomaly_threshold = 0.55, context_variables = list(),
  target_variables = c("x1", "x2")
), cfg)
eng <- methods::new("DiagnosticEngine", config_path = cfg)
#> DiagnosticEngine initialized. Schema loaded from: file196237ee828a.yaml
eng <- ingest_time_course(eng, df)
#> Time course ingested successfully. Data locked at 100 rows by 3 schema variables.
eng <- extract_anomalies(eng, threshold = 0.55)
#> YAML threshold overridden. Using runtime threshold: 0.55
#> Training Isolation Forest (ntrees=20, sample_size=32) and scoring feature space...
#> Anomaly extraction complete. 22 extreme events isolated (Score >= 0.55).
head(get_scored_time_course(eng))
#>             timestamp         x1         x2 anomaly_score
#> 1 2025-01-01 00:00:00  1.3709584  1.2009654     0.4642434
#> 2 2025-01-01 01:00:00 -0.5646982  1.0447511     0.4270152
#> 3 2025-01-01 02:00:00  0.3631284 -1.0032086     0.4365019
#> 4 2025-01-01 03:00:00  0.6328626  1.8484819     0.5580022
#> 5 2025-01-01 04:00:00  0.4042683 -0.6667734     0.3888140
#> 6 2025-01-01 05:00:00 -0.1061245  0.1055138     0.3592879
unlink(cfg)
```
