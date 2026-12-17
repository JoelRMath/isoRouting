# Extract Topological Medoids

Extract Topological Medoids

## Usage

``` r
extract_medoids(object, threshold = NULL, N = NULL, k = NULL)

# S4 method for class 'DiagnosticEngine'
extract_medoids(object, threshold = NULL, N = NULL, k = NULL)
```

## Arguments

- object:

  A `DiagnosticEngine` object.

- threshold:

  Numeric. Optional. The anomaly score threshold to define the
  statistical substrate.

- N:

  Integer. Optional. The target number of anomalies to isolate.

- k:

  Integer. The number of archetypal clusters to extract.

## Value

An updated `DiagnosticEngine` S4 object with the `medoids`,
`cluster_radii`, and `baseline_signatures` slots populated for
downstream interpretation and streaming triage (and upstream anomaly,
distance, and calibration slots updated if `threshold` or `N` is
supplied).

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
#> DiagnosticEngine initialized. Schema loaded from: file19443e620b1c.yaml
eng <- ingest_time_course(eng, df)
#> Time course ingested successfully. Data locked at 100 rows by 3 schema variables.
eng <- extract_medoids(eng, N = 14, k = 2)
#> Mapped N = 14 to anomaly threshold = 0.5694
#> Slicing feature space at threshold = 0.5694...
#> YAML threshold overridden. Using runtime threshold: 0.56942060984756
#> Training Isolation Forest (ntrees=20, sample_size=32) and scoring feature space...
#> Anomaly extraction complete. 14 extreme events isolated (Score >= 0.56942060984756).
#> Extracting terminal node topology for 14 isolated events...
#> Computing topological Hamming distance proximity matrix...
#> Constructing DIANA hierarchical tree from forest topology...
#> Distance computation complete.
#> Calibrating cluster integrity from k=2 to k=8 using Global Silhouette...
#> Calibration complete. Mathematical recommendation based on maximum Global Silhouette: k=2
#> Extracting topological medoids for k = 2...
#> Medoid extraction complete. Archetypes and cluster radii saved.
unlink(cfg)
```
