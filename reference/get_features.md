# Get Feature Schema

Returns the target and context variables defined for the engine.

## Usage

``` r
get_features(object)

# S4 method for class 'DiagnosticEngine'
get_features(object)
```

## Arguments

- object:

  A DiagnosticEngine object.

## Value

A named `list` with two character vectors, `target_variables` and
`context_variables`, specifying the modeled features and contextual
columns parsed from the YAML configuration file.

## Examples

``` r
cfg <- tempfile(fileext = ".yaml")
yaml::write_yaml(list(
  ntrees = 20, sample_size = 32, temporal_window_hours = 2,
  anomaly_threshold = 0.55, context_variables = list(),
  target_variables = c("x1", "x2")
), cfg)
eng <- methods::new("DiagnosticEngine", config_path = cfg)
#> DiagnosticEngine initialized. Schema loaded from: file19441bb8705f.yaml
get_features(eng)
#> $target_variables
#> [1] "x1" "x2"
#> 
#> $context_variables
#> character(0)
#> 
unlink(cfg)
```
