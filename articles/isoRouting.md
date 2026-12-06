# Multivariate Time Series Anomaly Routing with isoRouting: an Application to HVAC Telemetry

## 1 From Multivariate Time Series to Anomaly Routing

Analyzing multivariate time series from physical and industrial systems
requires distinguishing true operational faults from routine dynamic
shifts across multiple coupled sensors. Turning raw sensor streams into
actionable diagnostics faces two fundamental hurdles:

- **Geometric complexity**: as variables interact nonlinearly across
  shifting operating regimes
- **Computational scalability**: where calibrating alert thresholds,
  clustering fault modes, and routing live telemetry must execute
  rapidly across tens of thousands of time points.

`isoRouting` addresses both challenges within a unified S4 pipeline,
bridging non-parametric anomaly isolation with fast, scale-free
clustering, fault archetypes, threshold diagnostics and streaming fault
triage.

### 1.1 Need for Handling Complex Variable Dependencies

Building predictive diagnostic models for multivariate time series
begins with feature selection. A standard machine learning reflex is to
compute a linear correlation matrix to identify and drop redundant
variables. While useful for simple stochastic processes, this linear
assumption frequently breaks down in physical domains.

In industrial Internet of Things (IoT) environments, for example,
variables are governed by causal, closed-loop mechanics. To illustrate
this, we load the `hvac_features` dataset (Turin HVAC telemetry ([Borda
2022](#ref-borda2022development))) provided with `isoRouting` and
examine the linear correlation across its 10 telemetry channels over
time (`timestamp`)

Data Loading Code

``` r

library(dplyr)
library(isoRouting)

# Load the bundled package data
data("hvac_features", package = "isoRouting")

# Restrict to raw variables (the package data also contains engineered features)
hvac_raw <- hvac_features |>
  select(
    t_supply, t_return, sp_return, t_saturation, t_outdoor,
    rh_supply, rh_return, rh_outdoor, energy, power
  )
```

Correlation Heatmap Code

``` r

library(ggcorrplot)

# Calculate correlation matrix
cor_matrix <- cor(hvac_raw, use = "pairwise.complete.obs")

# Set the diagonal to NA to de-emphasize trivial self-correlations
diag(cor_matrix) <- NA

# Generate the square ggplot-based heatmap
ggcorrplot(
  cor_matrix,
  method = "square",
  type = "full",
  lab = TRUE,              
  lab_size = 3.0,
  tl.cex = 11,
  lab_col = "black",      
  colors = c("#f8766d", "white", "#00bfc4"),
  outline.color = "gray90",
  legend.title = "Correlation"
) +
theme(
  axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
  axis.text.y = element_text()
) +
scale_y_discrete(limits = rev)
```

![](isoRouting_files/figure-html/fig-correlation-1.png)

Figure 1: Global Pearson correlation heatmap (Turin HVAC Raw Telemetry)

Based on the heatmap one could be tempted to remove some variables with
high correlation. However, examining the raw pairwise dependencies
reveals a much more complex geometric reality.

Scatterplot Code

``` r

library(GGally)

# 1. Custom function to calculate correlation and map it to a background color
custom_scatter_bg <- function(data, mapping, ...) {
  x_data <- GGally::eval_data_col(data, mapping$x)
  y_data <- GGally::eval_data_col(data, mapping$y)
 
  corr <- cor(x_data, y_data, use = "pairwise.complete.obs")
 
  color_fun <- colorRamp(c("#f8766d", "white", "#00bfc4"))
  scaled_corr <- (corr + 1) / 2
 
  rgb_vec <- color_fun(scaled_corr)
  hex_color <- rgb(rgb_vec[1], rgb_vec[2], rgb_vec[3], maxColorValue = 255)
 
  ggplot(data, mapping) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf,
             fill = hex_color, alpha = 0.4) +
    geom_point(...)
}

# 2. Generate the plot for a sample using the restricted raw data
set.seed(42)
p_pairs <- hvac_raw |>
  sample_n(2000) |>
  ggpairs(
    lower = list(continuous = wrap(custom_scatter_bg, alpha = 0.1, size = 0.5)),
    upper = list(continuous = wrap(custom_scatter_bg, alpha = 0.1, size = 0.5)),
    title = "Pairwise Scatterplot Matrix (Raw Telemetry)"
  ) +
  theme_minimal() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "gray80", fill = NA)
  )

p_pairs
```

![](isoRouting_files/figure-html/fig-pairs-plot-1.jpeg)

Figure 2: Scatterplot matrix with correlation-mapped backgrounds
(Sampled at n = 2,500)

The scatterplot matrix shows that linear correlation is an inadequate
measure here: variables form nonlinear clusters, distinct operating
modes, and hard boundaries dictated by mechanical limits and programmed
setpoints. Explicitly modeling these dependencies with parametric
methods would require a prohibitive expansion of interaction terms.

This geometric complexity is why `isoRouting` builds upon the
**Isolation Forest** algorithm ([Liu et al.
2008](#ref-liu2008isolation)). Rather than modeling the intricate
structure of normal operations, an Isolation Forest uses recursive
random partitioning to isolate observations that fall outside dense
operational regions.

### 1.2 Why `isoRouting`? Fast Calibration, Fault Archetypes, and Streaming Triage

While a standard Isolation Forest assigns an anomaly score
$`S(x) \in (0, 1)`$ to every timestamp, a raw score vector leaves
several operational questions unanswered:

- **Feature Selection & Attribution:** *Which engineered features
  actively drive anomaly isolation, and which ones dilute the upper tail
  of anomaly scores?*
- **Threshold Calibration:** *Where should we set the anomaly score
  cutoff?*
- **Fault Mode Discovery & $`k`$-Selection:** *What distinct physical
  fault types, called archetypes, exist inside the anomalous tail, and
  how many clusters ($`k`$) are structurally stable?*
- **Streaming Triage & Novelty Rejection:** *When new telemetry arrives,
  does an anomaly match a known historical archetype, or is it a novel
  failure mode?*
- **Novelty Sub-Clustering:** *Among newly flagged unknown anomalies,
  are we seeing isolated spikes or distinct emerging archetypes?*

`isoRouting` uses **the fitted Isolation Forest itself** as both the
anomaly detector and the similarity engine—extracting terminal leaf
memberships directly from the trees to keep every stage of exploration,
clustering, and live routing fast:

- **Fast Scoring & Feature Auditing (`extract_anomalies`,
  `ablate_features`):** Because each tree in an Isolation Forest
  (`isotree`) is grown on a small, fixed random subsample of
  observations (`sample_size`, $`\psi = 256`$) rather than the full time
  series of length $`N`$, tree construction scales as
  $`\mathcal{O}(n_t \psi \log \psi)`$ (where $`n_t`$ is the number of
  trees) and scoring scales linearly as
  $`\mathcal{O}(N n_t \log \psi)`$. This allows users to rapidly audit
  candidate feature sets via permutation or medoid feature ablation
  ([`ablate_features()`](https://joelrmath.github.io/isoRouting/reference/ablate_features.md))
  without computational bottlenecks.
- **Objective Threshold Calibration ($`D`$ and $`\text{LID}`$):** Rather
  than guessing a score cutoff, users can sweep candidate thresholds
  ([`evaluate_k_stability()`](https://joelrmath.github.io/isoRouting/reference/evaluate_k_stability.md))
  to rapidly generate diagnostic profiles for the resulting subset of
  $`N_a`$ threshold-induced anomalies ($`N_a \ll N`$):
  - **Hartigan’s Dip Statistic ($`D`$)** ([Hartigan and Hartigan
    1985](#ref-hartigan1985dip)) tests pairwise tail distances for
    multimodality, indicating when the tail separates into distinct
    fault clusters.
  - **Local Intrinsic Dimensionality ($`\text{LID}`$)** ([Amsaleg et al.
    2015](#ref-amsaleg2015estimating); [Houle
    2017](#ref-houle2017local)) estimates the local degrees of freedom
    via $`k`$-nearest neighbor distances, identifying when anomalies
    collapse onto constrained mechanical trajectories
    ($`\text{LID} \ll p`$, where $`p`$ is the number of features) rather
    than diffuse background noise.
  - Both measures are minimally sensitive to subset size $`N_a`$ (e.g.,
    $`D`$ is a scale-free effect size), and their computational speed
    makes it practical to benchmark observed values against Monte Carlo
    null distributions
    ([`simulate_dip_control()`](https://joelrmath.github.io/isoRouting/reference/simulate_dip_control.md),
    [`simulate_lid_control()`](https://joelrmath.github.io/isoRouting/reference/simulate_lid_control.md)).
- **Scale-Free Clustering & Fault Archetypes (`compute_distances`):**
  Instead of comparing raw sensors with incompatible units, `isoRouting`
  extracts the $`N_a \times n_t`$ matrix of terminal leaf IDs from the
  forest and computes pairwise **Hamming distances** (the fraction of
  trees in which two points land in different leaves). Partitioning this
  scale-free distance matrix via divisive hierarchical clustering
  (**DIANA** ([Kaufman and Rousseeuw 1990](#ref-kaufman1990finding)))
  splits broad anomalies into specific fault regimes and summarizes each
  cluster by its **medoid**—an actual historical observation that serves
  as the cluster’s representative **archetype**.
- **Fast Streaming Triage & Novelty Detection (`predict_stream`):**
  Incoming observations ($`N_{\text{new}}`$) are scored and routed by
  comparing their leaf memberships solely against the $`k`$ cluster
  medoids in $`\mathcal{O}(N_{\text{new}} n_t (\log \psi + k))`$ time.
  Points falling within a cluster’s calibrated radius are labeled with
  that known archetype; points outside all $`k`$ radii are flagged as
  **novel anomalies** for further inspection and can be sub-clustered
  into emerging archetypes when warranted.

[Table 1](#tbl-complexity) summarizes the asymptotic time complexity
across each stage of the `isoRouting` pipeline.

| Pipeline Stage | S4 Method / Helper | Time Complexity |
|:---|:---|:---|
| **Forest Fit & Scoring** | [`extract_anomalies()`](https://joelrmath.github.io/isoRouting/reference/extract_anomalies.md) (`isotree`) | $`\mathcal{O}(n_t \psi \log \psi + N n_t \log \psi)`$ |
| **Leaf Hamming & DIANA** | [`compute_distances()`](https://joelrmath.github.io/isoRouting/reference/compute_distances.md) | $`\mathcal{O}(N_a^2 n_t + N_a^3)`$ |
| **Threshold Stability Sweep** | [`evaluate_k_stability()`](https://joelrmath.github.io/isoRouting/reference/evaluate_k_stability.md) | $`\mathcal{O}(N_{\max}^2 n_t + S(N_{\max}^3 + K N_{\max}^2))`$ |
| **Threshold Controls ($`D`$, $`\text{LID}`$)** | [`simulate_dip_control()`](https://joelrmath.github.io/isoRouting/reference/simulate_dip_control.md), [`simulate_lid_control()`](https://joelrmath.github.io/isoRouting/reference/simulate_lid_control.md) | $`\mathcal{O}(M N_{\max}^2 (n_t + S \log N_{\max}))`$ |
| **Medoid Feature Ablation** | [`ablate_features()`](https://joelrmath.github.io/isoRouting/reference/ablate_features.md) | $`\mathcal{O}(p N + p k n_t \log \psi)`$ |
| **Streaming Triage** | [`predict_stream()`](https://joelrmath.github.io/isoRouting/reference/predict_stream.md) | $`\mathcal{O}(N_{\text{new}} n_t (\log \psi + k))`$ |

Table 1: Asymptotic time complexity across the `isoRouting` pipeline
($`N`$: series length; $`N_a, N_{\max} \ll N`$: extracted tail
anomalies; $`n_t`$: number of trees; $`\psi`$: subsample size; $`p`$:
target features; $`k`$: selected archetypes; $`K`$: candidate cluster
counts tested; $`S`$: threshold/sample-size sweep steps; $`M`$: Monte
Carlo iterations; $`N_{\text{new}}`$: streaming observations).

## 2 Engine Workflow

The `isoRouting` package is built around the `DiagnosticEngine`, a
state-based S4 class designed to enforce a sequential workflow. The
engine tracks its internal state , ensuring that prerequisites—such as
data ingestion, anomaly scoring, and topological distance
computation—are completed in the correct order before advanced
diagnostic or routing methods can be executed.

### 2.1 Execution Lifecycle

The chronological lifecycle of the `DiagnosticEngine`, from
uninitialized configuration to committed forensic ledgers, is outlined
in [Table 2](#tbl-engine-workflow).

Workflow Table Code

``` r

library(knitr)
library(dplyr)

workflow_summary <- data.frame(
  Step = 1:7,
  Method = c(
    "`initialize(config_path)`",
    "`ingest_time_course(data)`",
    "`extract_anomalies(threshold)`",
    "`compute_distances()`",
    "`calibrate(min_k, max_k)`",
    "`extract_medoids(k)`",
    "`commit_ledger()` / `route_time_course()`"
  ),
  Starting_State = c(
    "Uninitialized",
    "Initialized",
    "Time Course Ingested",
    "Anomalies Extracted",
    "Distances Computed",
    "Calibrated",
    "Medoids Extracted"
  ),
  Resulting_State = c(
    "Initialized",
    "Time Course Ingested",
    "Anomalies Extracted",
    "Distances Computed",
    "Calibrated",
    "Medoids Extracted",
    "Ledger Committed"
  ),
  Operational_Purpose = c(
    "Parses the YAML schema, target variables, and machine learning hyperparameters.",
    "Validates timestamps, enforces temporal continuity, and isolates target variables.",
    "Trains the Isolation Forest model, scores the entire time course, and filters extreme events.",
    "Extracts terminal leaf nodes and computes the size-agnostic proportional Hamming distance matrix.",
    "Applies divisive hierarchical clustering (DIANA) across k-values to maximize global silhouette width.",
    "Identifies physical time-series archetypes (medoids) and computes empirical cluster radii (event horizons).",
    "Ranks historical anomalies by distance to medoid, or projects the full time series to track sub-threshold evolution."
  ),
  stringsAsFactors = FALSE
)

kable(
  workflow_summary, 
  col.names = c("Step", "Engine Method", "Input State", "Output State", "Operational Purpose"),
  caption = "Chronological execution lifecycle and state transitions of the DiagnosticEngine S4 class."
)
```

| Step | Engine Method | Input State | Output State | Operational Purpose |
|---:|:---|:---|:---|:---|
| 1 | `initialize(config_path)` | Uninitialized | Initialized | Parses the YAML schema, target variables, and machine learning hyperparameters. |
| 2 | `ingest_time_course(data)` | Initialized | Time Course Ingested | Validates timestamps, enforces temporal continuity, and isolates target variables. |
| 3 | `extract_anomalies(threshold)` | Time Course Ingested | Anomalies Extracted | Trains the Isolation Forest model, scores the entire time course, and filters extreme events. |
| 4 | [`compute_distances()`](https://joelrmath.github.io/isoRouting/reference/compute_distances.md) | Anomalies Extracted | Distances Computed | Extracts terminal leaf nodes and computes the size-agnostic proportional Hamming distance matrix. |
| 5 | `calibrate(min_k, max_k)` | Distances Computed | Calibrated | Applies divisive hierarchical clustering (DIANA) across k-values to maximize global silhouette width. |
| 6 | `extract_medoids(k)` | Calibrated | Medoids Extracted | Identifies physical time-series archetypes (medoids) and computes empirical cluster radii (event horizons). |
| 7 | [`commit_ledger()`](https://joelrmath.github.io/isoRouting/reference/commit_ledger.md) / [`route_time_course()`](https://joelrmath.github.io/isoRouting/reference/route_time_course.md) | Medoids Extracted | Ledger Committed | Ranks historical anomalies by distance to medoid, or projects the full time series to track sub-threshold evolution. |

Table 2: Chronological execution lifecycle and state transitions of the
DiagnosticEngine S4 class.

### 2.2 Data Accessors

Once data has been generated during the engine’s lifecycle, getter
methods allow users to safely extract internal slots and analytical
results into standard R data frames or lists without directly accessing
S4 slots ([Table 3](#tbl-getters)).

Accessors Table Code

``` r

library(knitr)
library(dplyr)

getter_summary <- data.frame(
  Method = c(
    "`get_hyperparameters(engine)`",
    "`get_features(engine)`",
    "`get_time_course(engine)`",
    "`get_scored_time_course(engine)`",
    "`get_ledger(engine)`",
    "`get_medoids(engine)`",
    "`route_time_course(engine)`"
  ),
  Required_State = c(
    "Initialized (Any)",
    "Initialized (Any)",
    "Time Course Ingested",
    "Anomalies Extracted",
    "Ledger Committed",
    "Medoids Extracted",
    "Medoids Extracted"
  ),
  Return_Type = c(
    "`list`",
    "`list`",
    "`data.frame`",
    "`data.frame`",
    "`data.frame`",
    "`data.frame`",
    "`data.frame`"
  ),
  Description = c(
    "Returns parsed machine learning parameters including `ntrees`, `sample_size`, and the anomaly threshold.",
    "Returns the parsed YAML feature schema, separating target variables from context variables.",
    "Returns the schema-validated raw time series data containing timestamps and target/context features.",
    "Returns the full time course augmented with continuous Isolation Forest anomaly scores for every timestamp.",
    "Returns the ranked historical ledger mapping every isolated extreme event to its closest medoid and topological distance.",
    "Returns a flattened data frame combining the raw time-course windows surrounding each physical archetype (medoid).",
    "Returns the full time course routed via empirical cluster radii, classifying sub-threshold points and background noise."
  ),
  stringsAsFactors = FALSE
)

kable(
  getter_summary,
  col.names = c("Getter Method", "Minimum Required State", "Return Type", "Description"),
  caption = "Accessors and data retrieval methods for the DiagnosticEngine class."
)
```

| Getter Method | Minimum Required State | Return Type | Description |
|:---|:---|:---|:---|
| `get_hyperparameters(engine)` | Initialized (Any) | `list` | Returns parsed machine learning parameters including `ntrees`, `sample_size`, and the anomaly threshold. |
| `get_features(engine)` | Initialized (Any) | `list` | Returns the parsed YAML feature schema, separating target variables from context variables. |
| `get_time_course(engine)` | Time Course Ingested | `data.frame` | Returns the schema-validated raw time series data containing timestamps and target/context features. |
| `get_scored_time_course(engine)` | Anomalies Extracted | `data.frame` | Returns the full time course augmented with continuous Isolation Forest anomaly scores for every timestamp. |
| `get_ledger(engine)` | Ledger Committed | `data.frame` | Returns the ranked historical ledger mapping every isolated extreme event to its closest medoid and topological distance. |
| `get_medoids(engine)` | Medoids Extracted | `data.frame` | Returns a flattened data frame combining the raw time-course windows surrounding each physical archetype (medoid). |
| `route_time_course(engine)` | Medoids Extracted | `data.frame` | Returns the full time course routed via empirical cluster radii, classifying sub-threshold points and background noise. |

Table 3: Accessors and data retrieval methods for the DiagnosticEngine
class.

### 2.3 Diagnostic, Optimization, and Streaming Methods

Beyond basic lifecycle transitions, the engine provides advanced methods
for stability evaluation, anomaly score threshold tuning,
explainability, and online operational streaming
([Table 4](#tbl-diagnostics-methods)).

Diagnostics Table Code

``` r

library(knitr)
library(dplyr)

analytical_methods_summary <- data.frame(
  Method = c(
    "`evaluate_k_stability(engine, max_N, min_N)`",
    "`get_threshold_at_N(engine, n)`",
    "`explore_thresholds(engine, thresholds)`",
    "`ablate_features(engine)`",
    "`predict_stream(engine, new_data)`",
    "`isolate_novel_anomalies(engine, routed_data)`"
  ),
  Required_State = c(
    "Time Course Ingested",
    "Time Course Ingested",
    "Time Course Ingested",
    "Medoids Extracted",
    "Medoids Extracted",
    "Medoids Extracted"
  ),
  Return_Type = c(
    "`data.frame`",
    "`numeric`",
    "`data.frame`",
    "`data.frame`",
    "`data.frame`",
    "`DiagnosticEngine`"
  ),
  Description = c(
    "Sweeps a range of anomaly thresholds to evaluate cluster stability ($k$), distance heterogeneity ($D$), and local intrinsic dimensionality (LID).",
    "Identifies the Isolation Forest anomaly score threshold required to isolate the top $n$ most anomalous observations.",
    "Rapidly scores the feature space across a vector of test thresholds to map anomaly counts against score cutoffs.",
    "Performs Leave-One-Covariate-Out (LOCO) ablation on extracted medoids to measure score drops and rank feature importance.",
    "Routes new streaming telemetry into established baseline archetypes via empirical cluster radii or flags severe out-of-radius observations as `Novel Anomaly`.",
    "Branches a calibrated baseline engine onto the `Novel Anomaly` subset from `predict_stream()`, calibrating novel sub-clusters, extracting medoids, and committing a novel forensic ledger."
  ),
  stringsAsFactors = FALSE
)

kable(
  analytical_methods_summary,
  col.names = c("Analytical Method", "Minimum Required State", "Return Type", "Description"),
  caption = "Diagnostic, optimization, and streaming methods for the DiagnosticEngine class."
)
```

| Analytical Method | Minimum Required State | Return Type | Description |
|:---|:---|:---|:---|
| `evaluate_k_stability(engine, max_N, min_N)` | Time Course Ingested | `data.frame` | Sweeps a range of anomaly thresholds to evaluate cluster stability ($`k`$), distance heterogeneity ($`D`$), and local intrinsic dimensionality (LID). |
| `get_threshold_at_N(engine, n)` | Time Course Ingested | `numeric` | Identifies the Isolation Forest anomaly score threshold required to isolate the top $`n`$ most anomalous observations. |
| `explore_thresholds(engine, thresholds)` | Time Course Ingested | `data.frame` | Rapidly scores the feature space across a vector of test thresholds to map anomaly counts against score cutoffs. |
| `ablate_features(engine)` | Medoids Extracted | `data.frame` | Performs Leave-One-Covariate-Out (LOCO) ablation on extracted medoids to measure score drops and rank feature importance. |
| `predict_stream(engine, new_data)` | Medoids Extracted | `data.frame` | Routes new streaming telemetry into established baseline archetypes via empirical cluster radii or flags severe out-of-radius observations as `Novel Anomaly`. |
| `isolate_novel_anomalies(engine, routed_data)` | Medoids Extracted | `DiagnosticEngine` | Branches a calibrated baseline engine onto the `Novel Anomaly` subset from [`predict_stream()`](https://joelrmath.github.io/isoRouting/reference/predict_stream.md), calibrating novel sub-clusters, extracting medoids, and committing a novel forensic ledger. |

Table 4: Diagnostic, optimization, and streaming methods for the
DiagnosticEngine class.

### 2.4 Standalone Helper Functions

Finally, isoRouting supplies a set of standalone utility functions to
support time-series validation, distance metrics, and Monte Carlo
control simulations ([Table 5](#tbl-helper-functions)).

Helpers Table Code

``` r

library(knitr)
library(dplyr)

helpers_summary <- data.frame(
  Function = c(
    "`assess_forest_stability(...)`",
    "`check_time_continuity(...)`",
    "`compute_lid_profile(...)`",
    "`simulate_lid_control(...)`",
    "`simulate_dip_control(...)`",
    "`compute_dip_statistic(...)`"
  ),
  Return_Type = c(
    "`data.frame`",
    "`list`",
    "`list`",
    "`data.frame`",
    "`data.frame`",
    "`numeric`"
  ),
  Description = c(
    "Conducts a grid search across tree counts and sample sizes to evaluate Spearman rank correlation of anomaly scores against a baseline model.",
    "Validates time-series regularity by calculating time differences between consecutive timestamps and detecting discontinuities exceeding a given tolerance.",
    "Calculates the Local Intrinsic Dimensionality (LID) profile (global mean, min, and max cluster LID) using a maximum likelihood estimator across $k$-nearest neighbors.",
    "Generates a Monte Carlo control baseline for LID by uniformly sampling $N$ observations and computing expected baseline dimensionality distributions.",
    "Estimates the baseline distance heterogeneity via Monte Carlo simulations, producing expected quantiles for Hartigan's Dip statistic.",
    "Evaluates the pairwise distance distribution of a manifold using Hartigan's test to detect structural multimodality (clustering tendency)."
  ),
  stringsAsFactors = FALSE
)

kable(
  helpers_summary,
  col.names = c("Helper Function", "Return Type", "Description"),
  caption = "Diagnostic helpers, validation utilities, and Monte Carlo simulation control functions."
)
```

| Helper Function | Return Type | Description |
|:---|:---|:---|
| `assess_forest_stability(...)` | `data.frame` | Conducts a grid search across tree counts and sample sizes to evaluate Spearman rank correlation of anomaly scores against a baseline model. |
| `check_time_continuity(...)` | `list` | Validates time-series regularity by calculating time differences between consecutive timestamps and detecting discontinuities exceeding a given tolerance. |
| `compute_lid_profile(...)` | `list` | Calculates the Local Intrinsic Dimensionality (LID) profile (global mean, min, and max cluster LID) using a maximum likelihood estimator across $`k`$-nearest neighbors. |
| `simulate_lid_control(...)` | `data.frame` | Generates a Monte Carlo control baseline for LID by uniformly sampling $`N`$ observations and computing expected baseline dimensionality distributions. |
| `simulate_dip_control(...)` | `data.frame` | Estimates the baseline distance heterogeneity via Monte Carlo simulations, producing expected quantiles for Hartigan’s Dip statistic. |
| `compute_dip_statistic(...)` | `numeric` | Evaluates the pairwise distance distribution of a manifold using Hartigan’s test to detect structural multimodality (clustering tendency). |

Table 5: Diagnostic helpers, validation utilities, and Monte Carlo
simulation control functions.

## 3 Example of Workflow with Non-Engineered Features

We first illustrate `isoRouting` using a “naive” configuration built
strictly on the 10 raw telemetry channels of the Turin HVAC dataset.
Omitting dynamic feature engineering will provide a baseline that
highlights why encoding temporal rates of change is essential for
time-series anomaly routing.

### 3.1 Data Preparation and Temporal Integrity

The first step in the `isoRouting` pipeline is preparing the time-course
data. Because the engine’s core methods rely on regular time intervals,
`DiagnosticEngine` requires a properly formatted datetime column named
`timestamp` (`POSIXt`).

We begin by loading the Turin HVAC dataset bundled with the package and
verifying the `timestamp` column class:

Data Loading Code

``` r

library(isoRouting)
library(dplyr)
library(lubridate)

# Load the package-associated Turin HVAC dataset
data("hvac_features", package = "isoRouting")

# Verify the timestamp column is present and properly classed
class(hvac_features$timestamp)
```

    [1] "POSIXct" "POSIXt" 

Before initializing the engine, we scan the dataset for missing periods
using
[`check_time_continuity()`](https://joelrmath.github.io/isoRouting/reference/check_time_continuity.md):

Continuity Check Code

``` r

# Evaluate temporal continuity
continuity_check <- check_time_continuity(hvac_features$timestamp)

# Truncate gap_indices for display while printing the full interval summary
print(modifyList(continuity_check, list(
  gap_indices = c(head(continuity_check$gap_indices, 16), "...")
)))
```

    $is_continuous
    [1] FALSE

    $expected_interval_secs
    [1] 900

    $gap_indices
     [1] "7"    "101"  "195"  "289"  "383"  "477"  "571"  "665"  "759"  "853"
    [11] "947"  "1041" "1135" "1226" "1320" "1414" "..."

    $summary
    time_diffs
         900     2700     5400    84600    88200   174600   520200 15813000
       32815      351        2        2        2        1        1        1 

The output of
[`check_time_continuity()`](https://joelrmath.github.io/isoRouting/reference/check_time_continuity.md)
returns a boolean continuity flag alongside a frequency table of all
intervals between consecutive `timestamps`. While the standard polling
interval for the Turin HVAC system is 900 seconds (15 minutes),
`$summary` reveals a major discontinuity of 15,814,800 seconds
(approximately 6 months), alongside several minor outages ranging from a
few hours to six days.

Ingesting a 6-month gap would severely distort estimations performed by
`isoRouting`. However, the underlying Isolation Forest and distance
matrices can handle minor maintenance downtimes without requiring
synthetic data imputation.

Therefore, we will split the dataset into two distinct periods across
the 6-month boundary. We will use both early and late segments for
different purposes in this vignette. We also verify that both segments
are continuous within a 7-day tolerance.

Data Split and Validation

Data Split Code

``` r

# Calculate time differences to locate the 6-month gap
time_diffs <- as.numeric(difftime(
  hvac_features$timestamp[-1], 
  hvac_features$timestamp[-nrow(hvac_features)], 
  units = "secs"
))

# Locate the index of the largest gap (6-month shutdown)
major_gap_idx <- which.max(time_diffs)

# Bucket 1: Pre-Gap (~40% of data)
baseline_telemetry <- hvac_features |> 
  slice(1:major_gap_idx)

# Bucket 2: Post-Gap (~60% of data)
stream_telemetry <- hvac_features |> 
  slice((major_gap_idx + 1):n())

# Validate both buckets using a 7-day tolerance (604,800 seconds)
baseline_check <- check_time_continuity(baseline_telemetry$timestamp, 
                                        tolerance = 604800)
stream_check   <- check_time_continuity(stream_telemetry$timestamp, 
                                        tolerance = 604800)

if (!baseline_check$is_continuous || !stream_check$is_continuous) {
  stop("One or both  buckets contain large time discontinuities.")
} else {
  cat(sprintf(
    "Continuity verified (7-day tolerance): Baseline (%d rows) and Stream (%d rows).\n",
    nrow(baseline_telemetry), nrow(stream_telemetry)
  ))
}
```

    Continuity verified (7-day tolerance): Baseline (16542 rows) and Stream (16634 rows).

### 3.2 Engine Configuration and Initialization

The `DiagnosticEngine` uses a YAML configuration file to define its
model parameters and feature schema. We start with a naive configuration
that passes the raw sensor readings directly to the model.

In `isoRouting`, the schema divides variables into two categories:

- **Target Variables:** Variables used by the Isolation Forest to score
  anomalies and compute forest-based distances.
- **Context Variables:** Variables excluded from the model, but retained
  within the extracted medoid time windows for visual interpretation.

In this naive setup, we assign all 10 temperature, humidity, energy, and
power channels as target variables and leave the context variables
empty. We then instantiate the S4 object with
`new("DiagnosticEngine", config_path = ...)`.

Configuration and Instantiation Code

``` r

# Define the naive YAML schema using raw sensor values
yaml_naive <- "
ntrees: 500
sample_size: 256
temporal_window_hours: 2
anomaly_threshold: 0.60
context_variables: []
target_variables:
  - t_supply
  - t_return
  - sp_return
  - t_saturation
  - t_outdoor
  - rh_supply
  - rh_return
  - rh_outdoor
  - energy
  - power
"

# Write the configuration to a temporary file for ingestion
config_naive <- tempfile(pattern = "naive_config_", fileext = ".yml")
writeLines(yaml_naive, config_naive)

# Instantiate the DiagnosticEngine
engine <- new("DiagnosticEngine", config_path = config_naive)

# Verify the target and context variables parsed from the schema
get_features(engine)
```

    $target_variables
     [1] "t_supply"     "t_return"     "sp_return"    "t_saturation" "t_outdoor"
     [6] "rh_supply"    "rh_return"    "rh_outdoor"   "energy"       "power"

    $context_variables
    character(0)

### 3.3 Time Course Ingestion

Next, we load the baseline dataset into the S4 object using
[`ingest_time_course()`](https://joelrmath.github.io/isoRouting/reference/ingest_time_course.md).
This method verifies that the `timestamp` column is properly formatted
and that all `target_variables` from the YAML schema exist in the input
data frame. It also drops any columns not listed as target or context
variables before storing the validated time course in the engine.

Data Ingestion Code

``` r

# Ingest the historical baseline telemetry into the engine
engine <- ingest_time_course(engine, data = baseline_telemetry)

# Verify the updated lifecycle state of the engine
engine@domain_state
```

    [1] "time_course_ingested"

Data Ingestion Code

``` r

# Inspect the ingested data structure (features not listed in the YAML are dropped)
glimpse(get_time_course(engine))
```

    Rows: 16,542
    Columns: 11
    $ timestamp    <dttm> 2019-10-14 22:15:00, 2019-10-14 22:30:00, 2019-10-14 22:…
    $ t_supply     <dbl> 19.855, 19.850, 19.840, 19.830, 19.830, 19.835, 19.825, 1…
    $ t_return     <dbl> 20.430, 20.410, 20.380, 20.350, 20.320, 20.310, 20.300, 2…
    $ sp_return    <dbl> 18.5, 18.5, 18.5, 18.5, 18.5, 18.5, 18.5, 18.5, 18.5, 18.…
    $ t_saturation <dbl> 19.02, 19.02, 19.08, 19.08, 19.10, 19.12, 19.14, 19.20, 1…
    $ t_outdoor    <dbl> 20.3, 20.3, 20.3, 20.3, 20.3, 19.3, 19.3, 19.3, 19.3, 19.…
    $ rh_supply    <dbl> 71.32000, 71.47000, 71.43999, 71.58000, 71.60000, 71.6600…
    $ rh_return    <dbl> 59.00, 59.11, 59.31, 59.56, 59.66, 59.76, 59.90, 60.16, 6…
    $ rh_outdoor   <dbl> 82.0, 79.5, 77.0, 79.5, 82.0, 85.0, 88.0, 85.0, 88.0, 88.…
    $ energy       <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, …
    $ power        <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, …

### 3.4 Anomaly Extraction via Isolation Forest

With the time course ingested, we run
[`extract_anomalies()`](https://joelrmath.github.io/isoRouting/reference/extract_anomalies.md)
to score the dataset and isolate extreme events.

The `DiagnosticEngine` uses an Isolation Forest (`isotree`) to score the
target variables. Rather than relying on geometric distances, Isolation
Forests partition the data by randomly selecting a variable and a split
value. Because anomalies are rare and distinct, they require fewer
splits to isolate, resulting in shorter path lengths in the decision
trees and higher anomaly scores (scaled between 0 and 1).

Using the YAML parameters (`ntrees: 500`, `sample_size: 256`), the
engine trains the forest, scores the full baseline time course, and
stores observations with scores at or above the `0.60` threshold in the
`@anomalies` slot.

Anomaly Extraction Code

``` r

# Score the feature space and extract extreme events
engine <- extract_anomalies(engine)

# Verify the engine state
engine@domain_state
```

    [1] "anomalies_extracted"

Anomaly Extraction Code

``` r

# Check how many observations exceeded the 0.60 threshold
nrow(engine@anomalies)
```

    [1] 425

### 3.5 Visualizing the Threshold Landscape

In practice, choosing an anomaly threshold does not have to be
arbitrary. `isoRouting` provides two quick methods to explore the
relationship between the anomaly score threshold ($`T`$) and the number
of extracted events ($`N`$).

First,
[`explore_thresholds()`](https://joelrmath.github.io/isoRouting/reference/explore_thresholds.md)
scores the feature space across a sequence of candidate cutoffs without
altering the engine’s internal state, allowing users to plot the decay
curve of isolated events.

Threshold Exploration Code

``` r

# Generate a threshold landscape for the ingested baseline telemetry
threshold_curve <- explore_thresholds(engine, thresholds = seq(0.50, 0.75, by = 0.01))
```

Visualization Code

``` r

library(ggplot2)

# Plot the decay of extreme events
ggplot(threshold_curve, aes(x = Threshold, y = Event_Count)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "darkblue", size = 2) +
  geom_vline(xintercept = 0.60, linetype = "dashed", color = "red") +
  labs(
    title = "Anomaly Threshold Decay Curve",
    subtitle = "Red dashed line indicates the 0.60 YAML selection",
    x = "Isolation Forest Threshold",
    y = "Number of Extracted Events"
  ) +
  theme_minimal() + 
  theme(
    plot.title = element_text(size = 11),
    plot.subtitle = element_text(size = 9)
  )
```

![](isoRouting_files/figure-html/fig-naive-threshold-decay-1.png)

Figure 3: Anomaly threshold decay curve showing the reduction in
isolated extreme events as the Isolation Forest score threshold
increases.

Conversely, get_threshold_at_N() finds the score cutoff required to
isolate at least $`N`$ anomalies.

get_threshold_at_N Call Code

``` r

threshold <- get_threshold_at_N(engine, 40)
cat(paste0("Threshold = ", signif(threshold, 3), " yields at least 40 anomalies\n"))
```

    Threshold = 0.669 yields at least 40 anomalies

While these two methods map event counts to score cutoffs, they do not
indicate whether the isolated events form meaningful clusters. To
evaluate how clustering structure changes across thresholds,
`isoRouting` provides the
[`evaluate_k_stability()`](https://joelrmath.github.io/isoRouting/reference/evaluate_k_stability.md)
diagnostic method presented next.

### 3.6 Threshold Diagnostics

evaluate_k_stability Call Code

``` r

# Sweep across anomaly counts from N = 800 down to N = 20
stability_curve_naive <- evaluate_k_stability(engine, max_N = 800, min_N = 20, nb_steps = 61, max_k = 10)
```

Method
[`evaluate_k_stability()`](https://joelrmath.github.io/isoRouting/reference/evaluate_k_stability.md)
maps the anomaly score threshold ($`T`$) against three diagnostic
metrics. Rather than using Euclidean distances, `isoRouting` computes a
proportional Hamming distance: the fraction of trees in the forest where
two observations land in different terminal leaves. Because this metric
simply counts leaf disagreements, its scale ($`0`$ to $`1`$) does not
depend on the number of extracted anomalies.

- **Optimal Clusters ($`k`$)**: At each value of threshold $`T`$,
  divisive clustering ([Kaufman and Rousseeuw
  1990](#ref-kaufman1990finding)) groups the anomalies. The optimal
  cluster count $`k`$ (best tree cut) is selected by maximizing the
  global silhouette score ([Rousseeuw
  1987](#ref-rousseeuw1987silhouettes)). Plotting $`k`$ against $`T`$
  highlights threshold intervals (plateaus) where the cluster partition
  remains stable.
- **Hartigan’s Dip Statistic ($`D`$)**: Measures the multimodality of
  all pairwise Hamming distances ([Hartigan and Hartigan
  1985](#ref-hartigan1985dip)). High values of $`D`$ indicate strong
  distance heterogeneity—suggesting distances within clusters are likely
  smaller than distances between clusters.
- **Local Intrinsic Dimensionality (LID)**: Estimates the number of
  independent variables governing the isolated points ([Amsaleg et al.
  2015](#ref-amsaleg2015estimating)). A drop in LID suggests a system
  “breakdown,” where variables become more coupled due to a physical
  fault (e.g. a failed sensor freezing at a constant value reduces the
  effective degrees of freedom).

Diagnostics Plotting Wrapper

Ggplot Function Code

``` r

library(ggplot2)
library(dplyr)
library(tidyr)

# Define a reusable plotting wrapper
plot_topological_stability <- function(stability_df, plot_title, plot_subtitle) {
  
  # Pivot the profile dataframe for multi-panel plotting
  plot_data <- stability_df |>
    pivot_longer(
      cols = c(N_Anomalies, Opt_k, Hartigans_D, Global_LID), 
      names_to = "Metric", 
      values_to = "Value"
    ) |>
    mutate(Metric = factor(Metric, levels = c("N_Anomalies", "Hartigans_D", "Global_LID", "Opt_k")))
  
  # Identify the maximum Hartigan's D for highlighting
  max_dip <- plot_data |>
    filter(Metric == "Hartigans_D") |>
    filter(Value == max(Value, na.rm = TRUE)) |>
    slice(1)
  
  # Identify the minimum LID for highlighting
  min_lid <- plot_data |>
    filter(Metric == "Global_LID") |>
    filter(Value == min(Value, na.rm = TRUE)) |>
    slice(1)
  
  # Plot the 4-panel stability profile
  p <- ggplot(plot_data, aes(x = Threshold, y = Value, color = Metric)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    geom_point(data = max_dip, fill = "gold", color = "red", size = 3, shape = 21, stroke = 1.2) +
    geom_point(data = min_lid, fill = "gold", color = "red", size = 3, shape = 21, stroke = 1.2) +
    facet_wrap(
      ~Metric, 
      scales = "free_y", 
      ncol = 1,
      labeller = as_labeller(c(
        N_Anomalies = "Number of Anomalies (N)",
        Hartigans_D = "Cluster Effect Size (Hartigan's Dip Statistic)", 
        Global_LID = "Local Intrinsic Dimensionality (LID)",
        Opt_k = "Optimal Clusters (k)"
      ))
    ) +
    scale_color_manual(values = c(
      "N_Anomalies" = "#0072B2", 
      "Hartigans_D" = "#009E73", 
      "Global_LID" = "#CC79A7", 
      "Opt_k" = "#D55E00"
    )) +
    scale_x_continuous(n.breaks = 10) +
    labs(
      title = plot_title,
      subtitle = plot_subtitle,
      x = "Anomaly Threshold",
      y = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(), 
      plot.title = element_text(face = "bold", size = 12),
      plot.subtitle = element_text(size = 9),
      legend.position = "none",
      strip.text = element_text(face = "bold", size = 11)
    )
  
  return(p)
}
```

Plot Call Code

``` r

# Generate the Naive Plot
fig_naive <- plot_topological_stability(
  stability_curve_naive,
  plot_title = "Anomaly Threshold Diagnostics: Naive Configuration",
  plot_subtitle = "Mapping cluster plateaus (k), distance heterogeneity (D), and variable coupling (LID) across thresholds."
)

print(fig_naive)
```

![](isoRouting_files/figure-html/fig-naive-evaluate-stability-1.png)

Figure 4: Diagnostic profiles across anomaly thresholds using raw
telemetry features. Red-bordered gold circles mark the maximum
Hartigan’s D and minimum LID.

In [Figure 4](#fig-naive-evaluate-stability), the optimal cluster count
$`k`$ fluctuates heavily at lower thresholds before settling into a
broad plateau at $`k = 4`$ ($`T \in [0.644, 0.662]`$) and a final small
plateau at $`k = 2`$ ($`T \ge 0.664`$). Across the $`k = 4`$ plateau,
Hartigan’s $`D`$ begins to climb while LID drops steadily. Both metrics
reach their extremes in the $`k = 2`$ region: LID hits its minimum
($`\approx 3.15`$) at $`T \approx 0.664`$, and $`D`$ reaches its maximum
($`\approx 0.128`$) at $`T \approx 0.667`$.

To verify whether these $`D`$ and LID values differ significantly from
normal operating variations, we compare them against Monte Carlo control
distributions ([Phipson and Smyth 2010](#ref-phipson2010permutation))
generated by `isoRouting` helper functions
[`simulate_dip_control()`](https://joelrmath.github.io/isoRouting/reference/simulate_dip_control.md)
and
[`simulate_lid_control()`](https://joelrmath.github.io/isoRouting/reference/simulate_lid_control.md).

Control Dip Code

``` r

library(purrr)
library(dplyr)

n_sequence <- seq(20, 100, by = 20)
dip_control_naive <- simulate_dip_control(engine, N = n_sequence, iterations = 100)
```

Ggplot Function Code

``` r

library(ggplot2)

# Define a reusable plotting wrapper for all null profiles
plot_baseline_profile <- function(results_df, line_color, plot_title, plot_subtitle, y_label) {
  ggplot(results_df, aes(x = Threshold)) +
    geom_ribbon(aes(ymin = Q05, ymax = Q95), fill = line_color, alpha = 0.2) +
    geom_line(aes(y = Median), color = line_color, linewidth = 1.2) +
    geom_point(aes(y = Median), color = line_color, size = 3) +
    scale_x_continuous(n.breaks = 10) +
    labs(
      title = plot_title,
      subtitle = plot_subtitle,
      x = "Anomaly Threshold",
      y = y_label
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
}
```

Plot Call Code

``` r

# Generate the Naive Dip Plot
fig_dip_null_naive <- plot_baseline_profile(
  dip_control_naive,
  line_color = "#009E73", 
  plot_title = "Control Quantiles for Hartigan's D (Naive Configuration)",
  plot_subtitle = "Median and [5%, 95%] bounds estimated with Monte Carlo simulations.",
  y_label = "Hartigan's D"
)

print(fig_dip_null_naive)
```

![](isoRouting_files/figure-html/fig-naive-control-dip-1.png)

Figure 5: Simulated control bounds for Hartigan’s Dip Statistic (D). The
irregular spacing on the x-axis reflects evaluating the threshold at
discrete anomaly counts (N = 20 to 100).

For each sample size $`N \in [20, 100]`$,
[`simulate_dip_control()`](https://joelrmath.github.io/isoRouting/reference/simulate_dip_control.md)
uniformly samples $`N`$ observations from the full ingested time course,
builds an Isolation Forest Hamming distance matrix, and computes
Hartigan’s $`D`$ across 200 iterations. Because random samples are
dominated by normal operations, this preserves the natural variable
dependencies of the system. This also provides a conservative baseline
for expected distance heterogeneity, by potentially incorporating some
of the selected anomalies.

Comparing [Figure 4](#fig-naive-evaluate-stability) and
[Figure 5](#fig-naive-control-dip) shows that for $`T > 0.651`$
($`N \le 100`$), the observed $`D`$ rises from $`0.05`$ to $`0.128`$,
whereas the 95th percentile of the control distribution remains below
$`0.044`$ across most of the sweep and reaches at most $`0.050`$ at
$`N = 20`$. This confirms that the distance separation among the top
anomalies is not a mathematical artifact caused by calculating $`D`$
over pairwise distances, which are inherently interdependent.

Null LID Code

``` r

library(purrr)
library(dplyr)

# Run the LID Monte Carlo simulation across the same n_sequence
lid_results_naive <- simulate_lid_control(engine, N = n_sequence, iterations = 100)
```

Plot Call Code

``` r

fig_lid_naive <- plot_baseline_profile(
  lid_results_naive,
  line_color = "#CC79A7", 
  plot_title = "Control Quantiles for Intrinsic Dimensionality (Naive Configuration)",
  plot_subtitle = "Median and [5%, 95%] bounds estimated with Monte Carlo simulations.",
  y_label = "Local Intrinsic Dimensionality (LID)"
)

print(fig_lid_naive)
```

![](isoRouting_files/figure-html/fig-lid-control-1.png)

Figure 6: Simulated control bounds for Local Intrinsic Dimensionality
(LID).

[Figure 6](#fig-lid-control) applies the same Monte Carlo control
strategy to LID. While the observed anomaly LID in
[Figure 4](#fig-naive-evaluate-stability) stays between $`3.15`$ and
$`5.4`$, the 5th percentile of the control distribution in
[Figure 6](#fig-lid-control) never drops below $`8.0`$ (with median
values between $`9.8`$ and $`12.8`$). This confirms that the isolated
anomalies exhibit strong variable coupling—i.e., a loss of
variability—compared to normal system states.

### 3.7 Archetypes Extractions

Next, we extract the cluster medoids (the centrally representative
points of each cluster) utilizing the `extract_medoids` method. By
setting the target k to NULL, the algorithm automatically calibrates and
selects the optimal number of clusters by maximizing the global
silhouette score.

Note that this method does not return an isolated data point. The engine
utilizes the `temporal_window_hours` parameter defined in the YAML
configuration. For each identified medoid, it returns the physical
window surrounding the anomaly timestamp. Now, keep in mind that for
this naive yaml configuration, features fed to the Isolation Forest are
static ones: they have not been engineered to reflect change over time.
Therefore, **the presented time windows are not explanatory of the
anomalies**, only at best informative in terms of when they occur.

Medoids Extraction Code

``` r

library(dplyr)
library(tidyr)
library(stringr)

# Target the threshold where Hartigan's D peaks
th_maxD_naive <- stability_curve_naive$Threshold[which.max(stability_curve_naive$Hartigans_D)]

# The optimal k will be automatically chosen
target_k <- NULL

# Extract anomalies, compute distances, calibrate the tree, and extract medoids in one step
engine <- extract_medoids(engine, threshold = th_maxD_naive, k = target_k)
```

Medoids Plotting Wrapper

Medoid Plot Code

``` r

library(ggplot2)
library(dplyr)
library(tidyr)
library(stringr)

# Define the medoid plotting wrapper
plot_medoid_trajectories <- function(medoid_engine, plot_title, plot_subtitle, label_style = "numeric", vars_to_plot = NULL) {
  
  raw_medoids <- get_medoids(medoid_engine)
  schema <- get_features(medoid_engine)
  
  # Compute cluster sizes directly from the engine's hierarchical tree
  k_clusters <- length(medoid_engine@medoids)
  cluster_counts <- table(stats::cutree(medoid_engine@hierarchical_tree, k = k_clusters))
  
  # Allow targeting specific variables to prevent visual clutter
  if (is.null(vars_to_plot)) {
    plot_vars <- intersect(
      c(schema$context_variables, schema$target_variables), 
      colnames(raw_medoids)
    )
  } else {
    plot_vars <- intersect(vars_to_plot, colnames(raw_medoids))
  }
  
  format_var_name <- function(x) {
    str_to_title(str_replace_all(str_replace_all(x, "_15m", ""), "_", " "))
  }
  
  # Compute robust global bounds to anchor y-axes
  global_bounds <- medoid_engine@raw_time_course |>
    select(all_of(plot_vars)) |>
    pivot_longer(cols = everything(), names_to = "Variable", values_to = "Value") |>
    group_by(Variable) |>
    summarise(
      Min = quantile(Value, 0.01, na.rm = TRUE),
      Max = quantile(Value, 0.99, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      Variable_Clean = factor(Variable, levels = plot_vars, labels = sapply(plot_vars, format_var_name))
    )
  
  blank_data <- bind_rows(
    global_bounds |> select(Variable_Clean, Value = Min),
    global_bounds |> select(Variable_Clean, Value = Max)
  )
  
  # Prepare plotting data with cluster member counts (n) and Proximity decay
  plot_data <- raw_medoids |>
    mutate(
      Relative_Time = as.numeric(difftime(timestamp, medoid_timestamp, units = "hours")),
      cluster_id = as.numeric(str_extract(cluster, "\\d+")),
      n_members = as.integer(cluster_counts[as.character(cluster_id)]),
      Archetype_Base = if (label_style == "alpha") {
        paste("Archetype", LETTERS[cluster_id])
      } else {
        str_replace(cluster, "Cluster", "Archetype")
      },
      Archetype = sprintf("%s (%d)", Archetype_Base, n_members),
      Proximity = 1 - (abs(Relative_Time) / max(abs(Relative_Time), na.rm = TRUE))
    ) |>
    mutate(
      Archetype = factor(Archetype, levels = unique(Archetype[order(cluster_id)]))
    ) |>
    pivot_longer(
      cols = all_of(plot_vars),
      names_to = "Variable",
      values_to = "Value"
    ) |>
    mutate(
      Variable_Clean = factor(Variable, levels = plot_vars, labels = sapply(plot_vars, format_var_name))
    )
  
  p <- ggplot(plot_data, aes(x = Relative_Time, y = Value, color = Variable_Clean)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "black", alpha = 0.5) +
    geom_line(aes(alpha = Proximity, linewidth = Proximity)) +
    geom_point(
      data = function(x) filter(x, Relative_Time == 0), 
      shape = 21, 
      color = "black",          
      size = 3.5,               
      stroke = 0.8,             
      aes(fill = Variable_Clean)
    ) +
    geom_blank(data = blank_data, aes(x = 0, y = Value), inherit.aes = FALSE) + 
    facet_grid(Variable_Clean ~ Archetype, scales = "free_y") +
    scale_color_viridis_d(option = "turbo") + 
    scale_fill_viridis_d(option = "turbo") + 
    scale_alpha_continuous(range = c(0.2, 1), guide = "none") +
    scale_linewidth_continuous(range = c(0.4, 2), guide = "none") +
    labs(
      title = plot_title,
      subtitle = plot_subtitle,
      x = "Relative Time from Anomaly (Hours)",
      y = "Telemetry Value"
    ) +
    theme_bw(base_size = 12) +
    theme(
      legend.position = "none",
      strip.text.x = element_text(face = "bold", size = 12),
      strip.text.y = element_text(face = "bold", size = 11, angle = 270), 
      strip.background = element_rect(fill = "#f0f0f0", color = "grey80", linewidth = 0.5),
      panel.grid.minor = element_blank(),
      panel.spacing = unit(0, "pt"),
      panel.border = element_rect(color = "grey80", fill = NA, linewidth = 1.0)
    )
  
  return(p)
}
```

Plot Call Code

``` r

# Visualization
fig_medoids_naive <- plot_medoid_trajectories(
  engine,
  plot_title = sprintf("Multivariate Trajectories of HVAC Faults (Naive Configuration, T=%.4f)", th_maxD_naive),
  plot_subtitle = "Archetypes extracted at the maximum Hartigan's D threshold."
)

print(fig_medoids_naive)
```

![](isoRouting_files/figure-html/fig-naive-medoids-1.png)

Figure 7: Multivariate time-course trajectories for the two extracted
HVAC fault archetypes at the maximum Hartigan’s D. The physical window
spans from two hours before to two hours after the detected anomaly
timestamp (dashed vertical line).

[Figure 7](#fig-naive-medoids) shows that targeting the maximum distance
heterogeneity with $`D`$ isolated two distinct physical faults. To
properly interpret these faults under the naive configuration, we must
look only at the anchor points at $`t=0`$, as these represent the only
data the clustering algorithm evaluated.

- **Archetype 1** is characterized at $`t=0`$ by an actively running
  system in a warm, humid external environment (high T Outdoor and Rh
  Outdoor). The system is consuming Power and Energy, and the internal
  variables reflect an active cooling state with relatively moderate
  supply and return temperatures. The system might not be able to
  sufficiently cool the building at this anomaly timestamp.
- **Archetype 2** represents a different state. At $`t=0`$, the active
  Power reading sits exactly at zero in a cool, dry external
  environment. Despite these cooler ambient conditions, the internal
  temperatures (T Supply, T Return, T Saturation) are anomalously
  hot—significantly higher than those in Archetype 1.

In conclusion, targeting the peak of Hartigan’s $`D`$ maximized the
distance between an actively powered, internally cool system operating
in a warm environment, and an unpowered, internally hot system sitting
in a cool environment.

## 4 Engineering Features for the Turin HVAC dataset

Raw sensor channels are static: each observation records the state of
the system at a single `timestamp` without capturing how variables
evolve over time. To design features that reflect the dynamics of the
HVAC unit, we first inspect a continuous one-week window of the raw
telemetry.

Show Code

``` r

library(dplyr)
library(tidyr)
library(ggplot2)
library(lubridate)
library(isoRouting)

# 1. Load the bundled package data
data("hvac_features", package = "isoRouting")

# 2. Instantiate the engine and ingest data strictly through the API
engine_exploratory <- new("DiagnosticEngine", config_path = config_naive)
engine_exploratory <- ingest_time_course(engine_exploratory, data = hvac_features)

# 3. Retrieve the validated telemetry using the S4 getter
hvac_valid <- get_time_course(engine_exploratory)

# 4. Extract a 1-week subset for visualization
hvac_week <- hvac_valid |>
  filter(
    timestamp >= ymd("2019-11-01", tz = "UTC"), 
    timestamp < ymd("2019-11-08", tz = "UTC")
  ) 

# 5. Pivot and plot
hvac_plot_all <- hvac_week |>
  pivot_longer(
    cols = -timestamp, 
    names_to = "Variable", 
    values_to = "Value"
  )

ggplot(hvac_plot_all, aes(x = timestamp, y = Value, color = Variable)) +
  geom_line(alpha = 0.8) +
  facet_wrap(~Variable, scales = "free_y", ncol = 1) +
  theme_minimal() +
  labs(
    title = "Comprehensive 1-Week HVAC Telemetry",
    subtitle = "Turin Dataset: Nov 1 - Nov 7, 2019",
    x = "Time", 
    y = "Measurement"
  ) +
  theme(
    legend.position = "none",
    strip.text = element_text(face = "bold")
  )
```

![](isoRouting_files/figure-html/fig-data-exploration-all-1.jpeg)

Figure 8: 1-Week Time Course of All System Variables

The most prominent characteristics in
[Figure 8](#fig-data-exploration-all) are the step changes across
variables like `energy`, `power`, and `t_supply`. These jumps reflect
the causal, closed-loop control mechanics of the HVAC system: crossing a
programmed threshold triggers a quick mechanical response.

These rapid state transitions also explain the separated clusters and
sharp boundaries seen earlier in [Figure 2](#fig-pairs-plot). Because
the unit switches quickly between discrete operating regimes, pairwise
scatterplots appear as isolated lines and dense clouds with few
intermediate values. To capture the transitions that govern the unit’s
physical behavior, we must engineer temporal features—such as short-term
differences and state durations—that encode rates of change
([Blázquez-Garcı́a et al. 2021](#ref-blazquez2021review); [Cook et al.
2019](#ref-cook2019anomaly)).

The following subsections examine the raw variable distributions and
state transitions to design each engineered feature.

### 4.1 Power and Energy

Code

``` r

library(ggplot2)
library(dplyr)
library(tidyr)
library(patchwork)

# Define uniform factor levels to ensure heatmaps align correctly
state_levels <- c("Low", "Medium", "High")

# --- 1. Top Row: Histograms ---
p_hist_energy <- hvac_valid |>
  ggplot(aes(x = energy)) +
  geom_histogram(bins = 150, fill = "#3b528b", color = "black", linewidth = 0.1) +
  theme_bw(base_size = 12) +
  labs(title = "Energy Distribution", x = "Energy", y = "Count") +
  theme(panel.grid.minor = element_blank())

p_hist_power <- hvac_valid |>
  ggplot(aes(x = power)) +
  geom_histogram(bins = 150, fill = "#21918c", color = "black", linewidth = 0.1) +
  theme_bw(base_size = 12) +
  labs(title = "Power Distribution", x = "Power", y = "Count") +
  theme(panel.grid.minor = element_blank())

# --- 2. Data Prep: Transition Matrices ---
# Energy transitions
trans_energy <- hvac_valid |>
  select(timestamp, energy) |>
  mutate(
    state = case_when(
      energy >= 0 & energy < 5 ~ "Low",
      energy >= 5 & energy < 10 ~ "Medium",
      energy >= 10 ~ "High"
    ),
    state = factor(state, levels = state_levels),
    prev_state = lag(state)
  ) |>
  filter(!is.na(prev_state) & state != prev_state) |>
  count(prev_state, state, name = "Count")

# Power transitions
trans_power <- hvac_valid |>
  select(timestamp, power) |>
  mutate(
    state = case_when(
      power >= 0 & power < 2 ~ "Low",
      power >= 2 & power < 4 ~ "Medium",
      power >= 4 ~ "High"
    ),
    state = factor(state, levels = state_levels),
    prev_state = lag(state)
  ) |>
  filter(!is.na(prev_state) & state != prev_state) |>
  count(prev_state, state, name = "Count")

# --- 3. Bottom Row: Heatmaps ---
plot_heatmap <- function(data, title, fill_color) {
  ggplot(data, aes(x = prev_state, y = state, fill = Count)) +
    geom_tile(color = "white", linewidth = 0.5) +
    geom_text(aes(label = Count), color = "white", fontface = "bold", size = 5) +
    scale_fill_gradient(low = "grey80", high = fill_color) +
    scale_x_discrete(drop = FALSE) +
    scale_y_discrete(drop = FALSE) +
    theme_minimal(base_size = 12) +
    labs(title = title, x = "Previous State", y = "New State") +
    theme(
      legend.position = "none",
      panel.grid = element_blank(),
      axis.text = element_text(face = "bold")
    )
}

p_heat_energy <- plot_heatmap(trans_energy, "Energy Transitions", "#3b528b")
p_heat_power <- plot_heatmap(trans_power, "Power Transitions", "#21918c")

# --- 4. Combine with Patchwork ---
layout <- (p_hist_energy | p_hist_power) / (p_heat_energy | p_heat_power)
layout + plot_annotation(
  title = "Power and Energy: Distributions and Transitions",
  theme = theme(plot.title = element_text(size = 16, face = "bold"))
)
```

![](isoRouting_files/figure-html/fig-energy-power-mechanics-1.png)

Figure 9: Top: Distributions of Energy and Power. Bottom: Transition
matrices detailing the frequency of state changes (static continuous
states are filtered out to highlight active transitions).

[Figure 9](#fig-energy-power-mechanics) displays the distributions and
state transitions for energy and power. The top histograms show that
both variables operate in three discrete bands: Low (off/standby),
Medium (partial load), and High (full load). The transition heatmaps in
the bottom row show that the control loop frequently bypasses the
intermediate state, relying heavily on direct Low-to-High and
High-to-Low jumps. Because a simple first difference
($`\Delta_{15m} = x_t - x_{t-1}`$) treats a Low-to-Medium step
($`\approx 0 \to 3`$) and a Medium-to-High step ($`\approx 3 \to 5.5`$)
as having similar magnitudes, we capture transitions with 15-minute
differences weighted by the current load level:

``` math
\text{dw\_x}(t) = x(t) \cdot \bigl(x(t) - x(t - 1)\bigr)
```
This weighted derivative amplifies transitions that terminate at high
power or energy loads and suppresses minor fluctuations near standby.

Data Preparation: Energy and Power State Co-occurrence

``` r

library(dplyr)

state_levels <- c("Low", "Medium", "High")

# Prepare co-occurrence data
mismatch_data <- hvac_valid |>
  select(timestamp, energy, power) |>
  mutate(
    energy_state = factor(case_when(
      energy >= 0 & energy < 5  ~ "Low",
      energy >= 5 & energy < 10 ~ "Medium",
      energy >= 10              ~ "High"
    ), levels = state_levels),
    power_state = factor(case_when(
      power >= 0 & power < 2 ~ "Low",
      power >= 2 & power < 4 ~ "Medium",
      power >= 4             ~ "High"
    ), levels = state_levels)
  ) |>
  count(energy_state, power_state, name = "Count")
```

Plot Code

``` r

library(ggplot2)

ggplot(mismatch_data, aes(x = energy_state, y = power_state, fill = Count)) +
  geom_tile(color = "white", linewidth = 0.5) +
  # Dynamically change text color based on background darkness
  geom_text(aes(label = Count, color = Count > 1000), fontface = "bold", size = 5) +
  scale_color_manual(values = c("black", "white")) +
  scale_fill_gradient(low = "grey95", high = "#e34a33", trans = "log10") +
  scale_x_discrete(drop = FALSE) +
  scale_y_discrete(drop = FALSE) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Energy vs. Power: State Co-occurrence",
    x     = "Energy State (15-min Accumulated)",
    y     = "Power State (Instantaneous)"
  ) +
  theme(
    legend.position = "none",
    panel.grid      = element_blank(),
    axis.text       = element_text(face = "bold")
  )
```

![](isoRouting_files/figure-html/fig-energy-power-mismatch-1.png)

Figure 10: Co-occurrence matrix of Energy and Power states. Off-diagonal
tiles represent temporal desynchronization where instantaneous power and
accumulated energy do not perfectly align.

Although energy and power are strongly coupled across the time course,
[Figure 10](#fig-energy-power-mismatch) reveals off-diagonal state
mismatches where instantaneous power and 15-minute accumulated energy
temporarily diverge during switching intervals. To preserve these
desynchronizations as potential fault indicators, we include both
weighted derivatives in the engineered feature set:

`dw_power(t) = power(t)(power(t)-power(t-1))`  
`dw_energy(t) = energy(t)(energy(t)-energy(t-1))`

#### Run-Length Features

We now examine the distributions of times spent in each `energy` and
`power` mode (Low, Medium an High). We call these times *dwell times*.

Data Preparation: Energy and Power Mode RLE Durations

``` r

library(dplyr)

# 1. Classify Energy and Power into their discrete operating modes
ep_modes <- hvac_valid |>
  arrange(timestamp) |>
  select(timestamp, energy, power) |>
  filter(!is.na(energy) & !is.na(power)) |>
  mutate(
    energy_mode = case_when(
      energy < 2.5  ~ "Low",
      energy <= 7.5 ~ "Medium",
      TRUE          ~ "High"
    ),
    power_mode = case_when(
      power < 1.0   ~ "Low",
      power <= 4.0  ~ "Medium",
      TRUE          ~ "High"
    )
  )

# 2. Helper to extract RLE durations (in hours) for each mode
extract_mode_runs <- function(mode_vec, var_name) {
  runs <- rle(mode_vec)
  data.frame(
    variable       = var_name,
    mode           = factor(runs$values, levels = c("Low", "Medium", "High")),
    length_15m     = runs$lengths,
    duration_hours = runs$lengths * 0.25
  )
}

mode_runs_df <- bind_rows(
  extract_mode_runs(ep_modes$energy_mode, "Energy"),
  extract_mode_runs(ep_modes$power_mode,  "Power")
)

# 3. Summary stats (Median, 95th percentile, and Max hours) for panel annotations
mode_stats <- mode_runs_df |>
  group_by(variable, mode) |>
  summarise(
    n_runs  = n(),
    med_hrs = median(duration_hours),
    q95_hrs = quantile(duration_hours, 0.95),
    max_hrs = max(duration_hours),
    .groups = "drop"
  ) |>
  mutate(
    label = sprintf(
      "Runs: %d\nMed: %.2f h\n95%%: %.1f h\nMax: %.1f h",
      n_runs, med_hrs, q95_hrs, max_hrs
    )
  )
```

Plot Code

``` r

library(ggplot2)

ggplot(mode_runs_df, aes(x = duration_hours, fill = mode)) +
  geom_histogram(binwidth = 0.5, boundary = 0, color = "black", alpha = 0.8) +
  facet_grid(variable ~ mode, scales = "free") +
  geom_text(
    data = mode_stats,
    aes(x = Inf, y = Inf, label = label),
    inherit.aes = FALSE,
    hjust = 1.1, vjust = 1.1, fontface = "bold", size = 3.2, color = "grey20"
  ) +
  scale_fill_manual(values = c("Low" = "#3b528b", "Medium" = "#21918c", "High" = "#5ec962")) +
  coord_cartesian(xlim = c(0, 24)) +
  theme_bw(base_size = 12) +
  labs(
    title    = "Dwell-Time Distributions by Operating Mode (Energy & Power)",
    subtitle = "Continuous hours spent in Low, Medium, and High states (x-axis zoomed to 0-24h)",
    x        = "Continuous Dwell Time (Hours)",
    y        = "Number of Runs"
  ) +
  theme(
    legend.position  = "none",
    strip.background = element_rect(fill = "#f0f0f0", color = "grey80"),
    strip.text       = element_text(face = "bold")
  )
```

![](isoRouting_files/figure-html/fig-energy-power-mode-rle-1.png)

Figure 11: Distribution of continuous dwell times (in hours) spent in
Low, Medium, and High operating modes for Energy and Power.

[Figure 11](#fig-energy-power-mode-rle) reveals wide distributions.
Notice some peaks likely driven by programmed building schedules—such as
the $`9.5`$-hour overnight shutdown peak in Low and the $`9`$- to
$`16`$-hour daytime operating peaks in High.

Still, because these distributions remain wide, we next examine how
adding these 6 dwell-time variables to the Isolation Forest training
changes the distribution of anomaly scores, as compared to the final set
of 24 engineered features we will ultimately select.

Data Preparation: 24 vs. 30 Features Anomaly Scoring

``` r

library(dplyr)
library(tidyr)
library(isotree)

# 1. Generate the 6 mode dwell-time columns in memory on hvac_features
get_mode_rl <- function(val_vec, low_cut, high_cut, target_mode) {
  mode_chr <- case_when(
    is.na(val_vec)      ~ "Missing",
    val_vec < low_cut   ~ "Low",
    val_vec <= high_cut ~ "Medium",
    TRUE                ~ "High"
  )
  tibble(m = mode_chr, grp = consecutive_id(mode_chr)) |>
    group_by(grp) |>
    mutate(rl = if_else(m == target_mode, as.numeric(row_number()), 0)) |>
    pull(rl)
}

df_comp <- hvac_features |>
  arrange(timestamp) |>
  mutate(
    power_low_run_len   = get_mode_rl(power,  1.0, 4.0, "Low"),
    power_med_run_len   = get_mode_rl(power,  1.0, 4.0, "Medium"),
    power_high_run_len  = get_mode_rl(power,  1.0, 4.0, "High"),
    energy_low_run_len  = get_mode_rl(energy, 2.5, 7.5, "Low"),
    energy_med_run_len  = get_mode_rl(energy, 2.5, 7.5, "Medium"),
    energy_high_run_len = get_mode_rl(energy, 2.5, 7.5, "High")
  )

vars_24 <- c(
  "dw_power", "dw_energy", "d_rh_outdoor", "d_t_outdoor",
  "d_t_return_15m", "t_ret_run_length", "t_ret_displacement",
  "control_error", "supply_delta",
  "d_t_supply_15m", "t_sup_run_length", "t_sup_displacement",
  "humidity_delta", "supply_margin", "return_margin",
  "d_humidity_delta_15m", "run_length_humidity_delta", "displacement_humidity_delta",
  "d_supply_margin_15m", "run_length_supply_margin", "displacement_supply_margin",
  "d_return_margin_15m", "run_length_return_margin", "displacement_return_margin"
)

vars_30 <- c(
  vars_24,
  "power_low_run_len", "power_med_run_len", "power_high_run_len",
  "energy_low_run_len", "energy_med_run_len", "energy_high_run_len"
)

fit_and_score <- function(df, cols) {
  set.seed(42)
  mat <- as.matrix(df[, cols])
  iso <- isolation.forest(mat, ntrees = 500, sample_size = 256, seed = 42, missing_action = "fail")
  predict(iso, mat)
}

scores_24_30 <- tibble(
  `24 Features (Core Engineered)` = fit_and_score(df_comp, vars_24),
  `30 Features (+6 Mode Dwell)`   = fit_and_score(df_comp, vars_30)
) |>
  pivot_longer(everything(), names_to = "Configuration", values_to = "Score") |>
  mutate(Configuration = factor(
    Configuration,
    levels = c("24 Features (Core Engineered)", "30 Features (+6 Mode Dwell)")
  ))

# 2. Compute tail summary statistics for plot annotations (cutoff = 0.50)
tail_stats <- scores_24_30 |>
  group_by(Configuration) |>
  summarise(
    n_50    = sum(Score >= 0.50),
    n_60    = sum(Score >= 0.60),
    max_s   = max(Score),
    .groups = "drop"
  ) |>
  mutate(
    label = sprintf(
      "Count (Score >= 0.50): %d\nCount (Score >= 0.60): %d\nMax Score: %.3f",
      n_50, n_60, max_s
    )
  )
```

Plot Code

``` r

library(ggplot2)
library(patchwork)

# High-contrast Okabe-Ito palette: Vermilion Orange-Red vs. Navy Blue
palette_contrast <- c(
  "24 Features (Core Engineered)" = "#D55E00",
  "30 Features (+6 Mode Dwell)"   = "#0072B2"
)

# 1. Top Panel: Full Anomaly Score Density Overlay
p_density <- ggplot(scores_24_30, aes(x = Score, fill = Configuration, color = Configuration)) +
  geom_density(alpha = 0.28, linewidth = 1.0) +
  geom_vline(xintercept = 0.50, linetype = "dashed", color = "grey30", linewidth = 0.7) +
  annotate(
    "text", x = 0.505, y = 14, label = "Tail Cutoff (0.50) ->",
    hjust = 0, fontface = "italic", size = 3.5, color = "grey20"
  ) +
  scale_fill_manual(values = palette_contrast) +
  scale_color_manual(values = palette_contrast) +
  theme_bw(base_size = 12) +
  labs(
    title    = "A. Full Anomaly Score Density Distributions (24 vs. 30 Features)",
    subtitle = "Adding 6 mode dwell-time counters shifts probability mass from the right tail (>= 0.50) into the 0.35-0.42 bulk",
    x        = "Anomaly Score",
    y        = "Density"
  ) +
  theme(legend.position = "top")

# 2. Bottom Panel: Upper Tail Comparison (Score >= 0.50) with Fixed Y-Axis
p_tail <- ggplot(filter(scores_24_30, Score >= 0.50), aes(x = Score, fill = Configuration, color = Configuration)) +
  geom_histogram(binwidth = 0.005, boundary = 0.50, alpha = 0.65, color = "white", linewidth = 0.2) +
  facet_wrap(~Configuration, ncol = 1, scales = "fixed") +
  geom_text(
    data = tail_stats,
    aes(x = Inf, y = Inf, label = label),
    inherit.aes = FALSE,
    hjust = 1.08, vjust = 1.25, fontface = "bold", size = 3.5, color = "grey15"
  ) +
  scale_fill_manual(values = palette_contrast) +
  scale_color_manual(values = palette_contrast) +
  theme_bw(base_size = 12) +
  labs(
    title    = "B. Upper Tail Comparison (Anomaly Score >= 0.50)",
    subtitle = "Adding 6 mode dwell-time counters reduces observations with Score >= 0.60 from 194 to 15",
    x        = "Anomaly Score",
    y        = "Observation Count"
  ) +
  theme(
    legend.position  = "none",
    strip.background = element_rect(fill = "#f0f0f0", color = "grey80"),
    strip.text       = element_text(face = "bold")
  )

# 3. Combine with patchwork
p_density / p_tail + plot_layout(heights = c(1, 1.35))
```

![](isoRouting_files/figure-html/fig-score-compression-24-vs-30-1.png)

Figure 12: Comparison of Isolation Forest anomaly score distributions
for the 24-feature core configuration versus the 30-feature
configuration (+6 mode dwell-time counters). Top: Full score density
overlay showing probability mass shifting from the right tail (\>= 0.50)
into the 0.35-0.42 bulk. Bottom: Upper-tail histograms (Score \>= 0.50)
on an identical y-axis.

[Figure 12](#fig-score-compression-24-vs-30) shows a drop in high
anomaly scores when the 6 dwell-time counters are added to the final set
of 24 features. This suggests that the added counters are not beneficial
to anomaly detection, but instead detrimental.

Now, the decrease in the anomaly score tail could be due to the
dimension jump from 24 to 30 features. To confirm that the tail
reduction is indeed caused by incorporating the dwell-time counters, we
perform a fixed-dimension control experiment: the Isolation Forest is
always trained on exactly 24 features drawn without replacement from the
30-feature pool using identical hyperparameters (`ntrees = 500`,
`sample_size = 256`, `seed = 42`). We first evaluate 200 unconditional
random subsets to establish an unbiased null distribution. Because
subsets containing only one or two dwell-time counters rarely occur
under uniform random draws, we supplement the experiment with 15
targeted random subsets for each of those two strata so the full
dilution trajectory is visible across all counter counts ($`k = 1`$
through $`6`$). The results are summarized in
[Figure 13](#fig-mc-feature-subset-control).

Data Preparation: Exact Monte Carlo 24-of-30 Feature Subset Permutation
Test

``` r

library(dplyr)
library(isotree)
library(parallel)

# 1. Prepare the 30-feature matrix (24 core + 6 mode dwell counters)
dwell_cols <- c(
  "power_low_run_len", "power_med_run_len", "power_high_run_len",
  "energy_low_run_len", "energy_med_run_len", "energy_high_run_len"
)

mat_30  <- as.matrix(df_comp[, vars_30])

chk <- Sys.getenv("_R_CHECK_LIMIT_CORES_", "")
n_cores <- if (.Platform$OS.type == "windows") {
  1L
} else if (nzchar(chk) && chk != "FALSE") {
  2L
} else {
  min(4L, max(1L, parallel::detectCores() - 1L))
}
# 2. Evaluate the actual 24-feature core configuration (ntrees = 100, seed = 42)
ntrees_mc <- 100L
iso_core <- isolation.forest(
  mat_30[, vars_24], ntrees = ntrees_mc, sample_size = 256,
  nthreads = 1L, seed = 42, missing_action = "fail"
)
scores_core      <- predict(iso_core, mat_30[, vars_24], nthreads = 1L)
obs_tail_mass_50 <- mean(scores_core >= 0.50)

# 3. Generate M = 100 unconditional random 24-feature subsets (for Panel A & p-value)
M <- 100L
set.seed(2026)
uncond_subsets <- lapply(seq_len(M), function(i) {
  sample(vars_30, size = 24, replace = FALSE)
})

# Supplement rare hypergeometric strata (k = 1 and k = 2) with 15 random subsets each
# so Panel B displays the full stepwise dilution curve across all k in {1..6}
sample_fixed_k <- function(k_target, n_reps) {
  lapply(seq_len(n_reps), function(i) {
    c(
      sample(dwell_cols, size = k_target, replace = FALSE),
      sample(vars_24, size = 24L - k_target, replace = FALSE)
    )
  })
}

supp_subsets <- c(sample_fixed_k(1L, 15L), sample_fixed_k(2L, 15L))
all_subsets  <- c(uncond_subsets, supp_subsets)
is_uncond    <- c(rep(TRUE, M), rep(FALSE, length(supp_subsets)))

# 4. Evaluate each fixed 24-feature subset using an exact 500-tree Isolation Forest
mc_workers <- if (.Platform$OS.type == "unix") n_cores else 1L

mc_all <- parallel::mclapply(seq_along(all_subsets), function(i) {
  sampled_vars <- all_subsets[[i]]
  n_dwell_in   <- sum(sampled_vars %in% dwell_cols)
  sub_mat      <- mat_30[, sampled_vars]
  
  iso_m <- isolation.forest(
    sub_mat, ntrees = ntrees_mc, sample_size = 256,
    nthreads = 1L, seed = 42, missing_action = "fail"
  )
  sc_m <- predict(iso_m, sub_mat, nthreads = 1L)
  
  tibble(
    iter          = i,
    unconditional = is_uncond[i],
    n_dwell       = factor(n_dwell_in, levels = as.character(0:6)),
    tail_mass_50  = mean(sc_m >= 0.50)
  )
}, mc.cores = mc_workers) |> bind_rows()

# Separate unconditional null draws (Panel A) from full stratified draws (Panel B)
mc_uncond <- filter(mc_all, unconditional)

# 5. Compute exact Phipson-Smyth permutation p-value on the unconditional draws
emp_pct <- 100 * mean(mc_uncond$tail_mass_50 <= obs_tail_mass_50)
p_val   <- (1 + sum(mc_uncond$tail_mass_50 >= obs_tail_mass_50)) / (M + 1)

# 6. Reference point for the core 24-feature configuration (0 dwell counters)
core_point_df <- tibble(
  n_dwell      = factor("0", levels = as.character(0:6)),
  tail_mass_50 = obs_tail_mass_50
)
```

Plot Code

``` r

library(ggplot2)
library(patchwork)

# 1. Panel A: Histogram of unconditional random 24-feature subsets
p_hist_mc <- ggplot(mc_uncond, aes(x = tail_mass_50 * 100)) +
  geom_histogram(bins = 25, fill = "#0072B2", color = "white", alpha = 0.75) +
  geom_vline(xintercept = obs_tail_mass_50 * 100, color = "#D55E00", linetype = "dashed", linewidth = 1.1) +
  annotate(
    "text",
    x = obs_tail_mass_50 * 100, y = Inf,
    label = sprintf("Core 24 Set\n(%.2f%%, p = %.4f)", obs_tail_mass_50 * 100, p_val),
    hjust = 1.08, vjust = 1.4, fontface = "bold", color = "#D55E00", size = 3.5
  ) +
  theme_bw(base_size = 11) +
  labs(
    title    = "A. Null Distribution of Tail Mass (d = 24)",
    subtitle = sprintf("%d random 24-of-30 subsets (ntrees = %d)", M, ntrees_mc),
    x        = "Upper-Tail Mass (% Score >= 0.50)",
    y        = "Number of Random Subsets"
  )

# 2. Panel B: Stepwise Dilution by Number of Included Mode Dwell Counters (0 to 6)
p_dwell_effect <- ggplot(mc_all, aes(x = n_dwell, y = tail_mass_50 * 100)) +
  geom_boxplot(fill = "#0072B2", alpha = 0.35, outlier.shape = NA, width = 0.5) +
  geom_jitter(aes(shape = unconditional), width = 0.15, alpha = 0.7, color = "#2C7BB6") +
  scale_shape_manual(
    values = c(`TRUE` = 16, `FALSE` = 2),
    labels = c(`TRUE` = "Unconditional (Panel A)", `FALSE` = "Stratified (k = 1, 2)"),
    name   = NULL
  ) +
  geom_point(
    data = core_point_df,
    aes(x = n_dwell, y = tail_mass_50 * 100),
    color = "#D55E00", size = 4.5, shape = 18
  ) +
  annotate(
    "text",
    x = "0", y = obs_tail_mass_50 * 100,
    label = "Core 24",
    hjust = -0.25, vjust = 0.5, fontface = "bold", color = "#D55E00", size = 3.4
  ) +
  scale_x_discrete(drop = FALSE) +
  theme_bw(base_size = 11) +
  theme(legend.position = "bottom") +
  labs(
    title    = "B. Impact of Mode Dwell Counters",
    subtitle = "Tail mass vs. dwell counter count at fixed d = 24",
    x        = "Mode Dwell Counters Included (d = 24)",
    y        = "Upper-Tail Mass (% Score >= 0.50)"
  )

(p_hist_mc | p_dwell_effect) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")
```

![](isoRouting_files/figure-html/fig-mc-feature-subset-control-1.png)

Figure 13: Monte Carlo permutation distribution of upper-tail
probability mass P(Score \>= 0.50) across random subsets of 24 features
drawn without replacement from the 30-feature pool (ntrees = 100). Left:
Unconditional null distribution of 100 random 24-feature subsets versus
the actual 24-feature core configuration (dashed orange-red line).
Right: Stepwise dilution of upper-tail mass across all mode dwell-time
counter counts k in {0, …, 6}, with k = 1, 2 supplemented by 15
stratified draws each.

As shown in Panel A, every unconditional random 24-feature combination
places only $`1.1\%`$ to $`4.0\%`$ of observations in the high-score
tail ($`\text{Score} \ge 0.50`$), whereas our core 24-feature set—the
only combination with zero dwell-time counters—reaches $`4.97\%`$
($`p = 0.0050`$). Panel B demonstrates a continuous, monotonic
contraction across the entire range: the more dwell-time counters a
24-feature subset includes, the further the high-score tail shrinks,
dropping from a median of $`4.3\%`$ when a single counter is included
down to $`1.8\%`$ when all six are present.

In conclusion, due to the fact that they tend to reduce anomaly scores,
dwell-time counters are not included as engineered features. Only
weighted derivatives are included for `power` and `energy`.

### 4.2 Outdoor Environmental Variables

Unlike the abrupt mechanical step-changes of the HVAC equipment, outdoor
environmental variables (`rh_outdoor` and `t_outdoor`) vary slowly and
continuously over time. We confirm this smoothness across the dataset by
checking two standard metrics: the lag-1 autocorrelation (which remains
close to 1 for smooth series) and the ratio of standard deviations of
step changes and raw values (which remains small for smooth series).

Show Code

``` r

library(dplyr)
library(stats)

hvac_valid |>
  arrange(timestamp) |>
  summarise(
    rh_autocorrelation = acf(rh_outdoor, lag.max = 1, plot = FALSE, na.action = na.pass)$acf[2],
    rh_sd_ratio = sd(rh_outdoor - lag(rh_outdoor), na.rm = TRUE) / sd(rh_outdoor, na.rm = TRUE),
    t_autocorrelation = acf(t_outdoor, lag.max = 1, plot = FALSE, na.action = na.pass)$acf[2],
    t_sd_ratio = sd(t_outdoor - lag(t_outdoor), na.rm = TRUE) / sd(t_outdoor, na.rm = TRUE)
  ) |>
  print()
```

    # A tibble: 1 × 4
      rh_autocorrelation rh_sd_ratio t_autocorrelation t_sd_ratio
                   <dbl>       <dbl>             <dbl>      <dbl>
    1              0.993       0.118             0.991      0.135

The results confirm the continuous nature of these environmental
features: both variables yield high autocorrelations (\>0.99) and low
step-to-raw variation ratios (\<0.14).

Data Preparation: Outdoor Weather

``` r

library(dplyr)

# Calculate 15-minute step changes
outdoor_features <- hvac_valid |>
  arrange(timestamp) |>
  select(timestamp, rh_outdoor, t_outdoor) |>
  mutate(
    rh_15m_diff = rh_outdoor - lag(rh_outdoor, n = 1),
    t_15m_diff  = t_outdoor - lag(t_outdoor, n = 1)
  )
```

Plot Code

``` r

library(ggplot2)
library(patchwork)

# --- 1. RH Plots (Left Column) ---
p_rh_raw <- ggplot(outdoor_features, aes(x = rh_outdoor)) +
  geom_histogram(bins = 100, fill = "#440154", color = "black", linewidth = 0.1) +
  theme_bw(base_size = 12) +
  labs(title = "Outdoor Humidity (Raw)", x = "Relative Humidity (%)", y = "Count")

p_rh_diff <- ggplot(outdoor_features, aes(x = rh_15m_diff)) +
  geom_histogram(bins = 100, fill = "#440154", color = "black", linewidth = 0.1) +
  theme_bw(base_size = 12) +
  labs(title = "15-Minute Step Change", x = "\u0394 RH (%)", y = "Count")

# --- 2. Temp Plots (Right Column) ---
p_t_raw <- ggplot(outdoor_features, aes(x = t_outdoor)) +
  geom_histogram(bins = 100, fill = "#c22b38", color = "black", linewidth = 0.1) +
  theme_bw(base_size = 12) +
  labs(title = "Outdoor Temperature (Raw)", x = "Temperature (\u00B0C)", y = "Count")

p_t_diff <- ggplot(outdoor_features, aes(x = t_15m_diff)) +
  geom_histogram(bins = 100, fill = "#c22b38", color = "black", linewidth = 0.1) +
  theme_bw(base_size = 12) +
  labs(title = "15-Minute Step Change", x = "\u0394 Temperature (\u00B0C)", y = "Count")

# --- 3. Combine with Patchwork ---
(p_rh_raw | p_t_raw) / (p_rh_diff | p_t_diff) +
  plot_annotation(
    title = "Outdoor Weather Sensors",
    theme = theme(plot.title = element_text(size = 16, face = "bold"))
  )
```

![](isoRouting_files/figure-html/fig-outdoor-environment-1.png)

Figure 14: Distributions of raw values and 15-minute changes for outdoor
relative humidity (left) and temperature (right). The narrow
distributions of the changes highlight the slow, continuous nature of
environmental shifts.

As shown in the bottom panels of [Figure 14](#fig-outdoor-environment),
the 15-minute changes for both temperature and humidity are tightly
clustered around zero. This narrow baseline makes the 15-minute step
change an effective feature for anomaly detection, allowing the
Isolation Forest to easily spot unusual weather events (such as sudden
temperature drops during storms) or sensor errors (such as abrupt
humidity dropouts).

``` math
\begin{aligned}
\text{d\_rh\_outdoor}(t) &= \text{rh\_outdoor}(t) - \text{rh\_outdoor}(t-1) \\
\text{d\_t\_outdoor}(t) &= \text{t\_outdoor}(t) - \text{t\_outdoor}(t-1)
\end{aligned}
```

### 4.3 Indoor Return Temperature (`t_return`)

To explore the behavior of `t_return`, we first examine its raw
distribution alongside its 15-minute and 1-hour temporal derivatives.

Data Preparation: Return Temperature Derivatives

``` r

library(dplyr)
library(tidyr)

t_return_eda <- hvac_valid |>
  arrange(timestamp) |>
  select(timestamp, t_return) |>
  mutate(
    t_ret_15m_diff = t_return - lag(t_return, n = 1),
    t_ret_1h_diff  = t_return - lag(t_return, n = 4)
  )

t_ret_long <- t_return_eda |>
  pivot_longer(
    cols      = c(t_return, t_ret_15m_diff, t_ret_1h_diff),
    names_to  = "metric",
    values_to = "value"
  ) |>
  mutate(
    metric = factor(
      metric,
      levels = c("t_return", "t_ret_15m_diff", "t_ret_1h_diff"),
      labels = c("Raw t_return (\u00B0C)", "15-Minute Derivative (\u0394 15m)", "1-Hour Derivative (\u0394 1h)")
    )
  )
```

Plot Code

``` r

library(ggplot2)

ggplot(t_ret_long, aes(x = value)) +
  geom_histogram(bins = 100, fill = "#c22b38", color = "black", linewidth = 0.1, alpha = 0.8) +
  facet_wrap(~metric, scales = "free", ncol = 1) +
  theme_bw(base_size = 12) +
  labs(x = "Value", y = "Frequency") +
  theme(
    strip.background = element_rect(fill = "#f0f0f0", color = "grey80"),
    strip.text = element_text(face = "bold")
  )
```

![](isoRouting_files/figure-html/fig-t-return-histograms-1.png)

Figure 15: Distributions of raw values and temporal derivatives for
return temperature across the full dataset.

Unlike outdoor environmental variables, the distribution of `t_return`
is smooth and continuous, lacking coarse sensor discretization. In
addition, the extended tails of the 1-hour derivative compared to the
tight 15-minute derivative suggest that temperature changes compound
over time. This hints at the presence of prolonged, continuous periods
of active heating or cooling. To quantify the durations of these
continuous phases, we apply Run Length Encoding (RLE). We classify
15-minute intervals with a derivative $`> 0.05^\circ\text{C}`$ as
*heating* and $`< -0.05^\circ\text{C}`$ as *cooling*, and calculate the
total consecutive time spent in each state.

Data Preparation: Return Temperature RLE Durations

``` r

library(dplyr)

t_return_runs <- hvac_valid |>
  arrange(timestamp) |>
  mutate(
    t_ret_15m_diff = t_return - lag(t_return),
    diff_sign = case_when(
      t_ret_15m_diff > 0.05  ~ "Heating (Increasing)",
      t_ret_15m_diff < -0.05 ~ "Cooling (Decreasing)",
      TRUE                   ~ "Stable"
    )
  ) |>
  filter(!is.na(diff_sign))

runs <- rle(t_return_runs$diff_sign)

run_df <- data.frame(
  state                = runs$values, length_15m_intervals = runs$lengths
) |>
  filter(state != "Stable") |>
  mutate(duration_hours = length_15m_intervals * 0.25)

anno_df <- run_df |>
  group_by(state) |>
  summarise(
    max_hrs = max(duration_hours),
    .groups = "drop"
  ) |>
  mutate(label = paste0("Max Duration:\n", max_hrs, " hours"))
```

Plot Code

``` r

library(ggplot2)

ggplot(run_df, aes(x = duration_hours, fill = state)) +
  geom_histogram(binwidth = 0.25, boundary = 0, color = "black", alpha = 0.8) +
  facet_wrap(~state, ncol = 1, scales = "free_y") +
  geom_text(
    data = anno_df,
    aes(x = 4.8, y = c(1000, 1000), label = label),
    inherit.aes = FALSE,
    hjust = 1, vjust = 1, fontface = "bold", size = 4, color = "grey30"
  ) +
  scale_fill_manual(values = c("Cooling (Decreasing)" = "#3b528b", "Heating (Increasing)" = "#c22b38")) +
  scale_x_continuous(breaks = seq(0, 5, by = 0.5)) +
  coord_cartesian(xlim = c(0, 5)) +
  theme_bw(base_size = 12) +
  labs(x = "Continuous Duration (Hours)", y = "Count of Occurrences") +
  theme(
    legend.position = "none",
    strip.background = element_rect(fill = "#f0f0f0", color = "grey80"),
    strip.text = element_text(face = "bold")
  )
```

![](isoRouting_files/figure-html/fig-t-return-run-histograms-1.png)

Figure 16: Histogram of continuous heating and cooling durations,
calculated using Run Length Encoding on the sign of the 15-minute
derivative.

[Figure 16](#fig-t-return-run-histograms) shows that continuous
operational states can persist for nearly 6 hours.

To help the Isolation Forest recognize anomalous prolonged cooling and
heating events, we incorporate two engineered features:

- **Signed Duration (`t_ret_run_length`)**: An integer counter of how
  many consecutive intervals the system has been moving in the current
  direction (positive for heating, negative for cooling). This
  represents time spent in a continuous state.
- **Cumulative Displacement (`t_ret_displacement`)**: The total
  temperature change since the current continuous run began. This
  captures the intensity of the state, separating passive environmental
  drift (long duration, low displacement) from active mechanical forcing
  (long duration, high displacement).

These features are defined as:

``` math
\begin{aligned}
\Delta \text{t\_return}_{15m}(t) &= \text{t\_return}(t) - \text{t\_return}(t-1) \\
\text{t\_ret\_run\_length}(t) &= k \times \text{direction} \\
\text{t\_ret\_displacement}(t) &= \sum_{i=0}^{k-1} \Delta \text{t\_return}_{15m}(t-i)
\end{aligned}
```

where $`k`$ represents the number of consecutive 15-minute intervals in
the current thermal `direction` (-1 for cooling and +1 for heating).

### 4.4 System Error, Thermal Effort, and Thermal Kinematics (`sp_return` & `t_supply`)

The variables `sp_return` (programmed setpoint) and `t_supply` (air
exiting the mechanical unit) are final key controls of the HVAC loop.
Their independent values do not directly convey the system’s
performance. For instance, a raw `t_supply` of $`22^\circ\text{C}`$
represents active heating if the room is $`18^\circ\text{C}`$, but
represents active cooling if the room is $`26^\circ\text{C}`$.

To provide the Isolation Forest with a better geometric manifold of the
system’s physical state, we engineer these relationships into two
temperature gaps:

Data Preparation: Control Error and Supply Delta

``` r

library(dplyr)
library(tidyr)

gaps_eda <- hvac_valid |>
  arrange(timestamp) |>
  select(timestamp, t_return, sp_return, t_supply) |>
  mutate(
    control_error = t_return - sp_return,
    supply_delta  = t_supply - t_return
  ) |>
  filter(!is.na(control_error) & !is.na(supply_delta))

gaps_long <- gaps_eda |>
  pivot_longer(
    cols      = c(control_error, supply_delta),
    names_to  = "metric",
    values_to = "value"
  ) |>
  mutate(
    metric = factor(
      metric,
      levels = c("control_error", "supply_delta"),
      labels = c(
        "Control Error (t_return - sp_return)",
        "Supply Delta (t_supply - t_return)"
      )
    )
  )
```

Plot Code

``` r

library(ggplot2)

ggplot(gaps_long, aes(x = value, fill = metric)) +
  geom_histogram(bins = 150, color = "black", alpha = 0.8, linewidth = 0.1) +
  facet_wrap(~metric, scales = "free", ncol = 1) +
  scale_fill_manual(values = c("#3b528b", "#e35932")) +
  theme_bw(base_size = 12) +
  labs(x = "Temperature Difference (\u00B0C)", y = "Frequency") +
  theme(
    legend.position = "none",
    strip.background = element_rect(fill = "#f0f0f0", color = "grey80"),
    strip.text = element_text(face = "bold")
  )
```

![](isoRouting_files/figure-html/fig-system-gaps-1.png)

Figure 17: Distributions of the Control Error (top) and Supply Delta
(bottom). The Supply Delta captures the operational states: idling (the
central spike at zero), active cooling (the left tail), active heating
(the right mound), and extreme mechanical anomalies (the distant
outliers).

- **Control Error (`control_error`)**: The difference between the actual
  room state and the programmed target: ‘t_return’ - ‘sp_return’. As
  shown in [Figure 17](#fig-system-gaps) (top), this yields a broad,
  negatively skewed distribution. Large deviations in this feature allow
  the algorithm to isolate moments where the system is failing to keep
  up with the environmental load.
- **Thermal Effort (`supply_delta`)**: The temperature difference
  ($`\Delta T`$) across the room: `t_supply - t_return`. As shown in
  [Figure 17](#fig-system-gaps) (bottom), this cleanly separates the
  system’s operational phases, isolating extreme mechanical effort
  (distant outliers) from standard idling or active cycles.

Next, as we did with `t_return`, we explore the durations of active
heating and cooling periods as defined by `t_supply`.

Data Preparation: Supply Temperature RLE Durations

``` r

library(dplyr)

supply_runs <- hvac_valid |>
  arrange(timestamp) |>
  mutate(
    t_sup_15m_diff = t_supply - lag(t_supply),
    diff_sign = case_when(
      t_sup_15m_diff > 0.05  ~ "Heating (Increasing)",
      t_sup_15m_diff < -0.05 ~ "Cooling (Decreasing)",
      TRUE                   ~ "Stable"
    )
  ) |>
  filter(!is.na(diff_sign))

runs <- rle(supply_runs$diff_sign)

run_df <- data.frame(
  state                = runs$values, length_15m_intervals = runs$lengths
) |>
  filter(state != "Stable") |>
  mutate(duration_hours = length_15m_intervals * 0.25)

anno_df <- run_df |>
  group_by(state) |>
  summarise(
    max_hrs = max(duration_hours),
    .groups = "drop"
  ) |>
  mutate(label = paste0("Max Duration:\n", max_hrs, " hours"))
```

Plot Code

``` r

library(ggplot2)

ggplot(run_df, aes(x = duration_hours, fill = state)) +
  geom_histogram(binwidth = 0.25, boundary = 0, color = "black", alpha = 0.8) +
  facet_wrap(~state, ncol = 1, scales = "free_y") +
  geom_text(
    data = anno_df,
    aes(x = Inf, y = Inf, label = label),
    inherit.aes = FALSE,
    hjust = 1.2, vjust = 1.5, fontface = "bold", size = 4, color = "grey30"
  ) +
  scale_fill_manual(values = c("Cooling (Decreasing)" = "#3b528b", "Heating (Increasing)" = "#e35932")) +
  scale_x_continuous(breaks = seq(0, 10, by = 0.5)) +
  theme_bw(base_size = 12) +
  labs(x = "Continuous Duration (Hours)", y = "Count of Occurrences") +
  theme(
    legend.position = "none",
    strip.background = element_rect(fill = "#f0f0f0", color = "grey80"),
    strip.text = element_text(face = "bold")
  )
```

![](isoRouting_files/figure-html/fig-t-supply-run-histograms-1.png)

Figure 18: Histogram of continuous heating and cooling durations for
supply air.

[Figure 18](#fig-t-supply-run-histograms) shows that modulation phases
can persist for up to 6 hours. To equip the Isolation Forest to detect
these prolonged periods, we incorporate the following features:

``` math
\begin{aligned}
\text{control\_error}(t) &= \text{t\_return}(t) - \text{sp\_return}(t) \\
\text{supply\_delta}(t) &= \text{t\_supply}(t) - \text{t\_return}(t) \\
\Delta \text{t\_supply}_{15m}(t) &= \text{t\_supply}(t) - \text{t\_supply}(t-1) \\
\text{t\_sup\_run\_length}(t) &= j \times \text{direction} \\
\text{t\_sup\_displacement}(t) &= \sum_{i=0}^{j-1} \Delta \text{t\_supply}_{15m}(t-i)
\end{aligned}
```

where $`j`$ represents the number of consecutive 15-minute intervals
moving in the same thermodynamic direction.

### 4.5 Humidity and Condensation (`rh_return`, `rh_supply` & `t_saturation`)

Variables `rh_return`, `rh_supply`, and `t_saturation` monitor and
control the moisture state of the HVAC system. Relative humidity and
saturation temperature are inherently coupled to air temperature.

To map these relationships, we engineer three primary differences:

``` math
\begin{aligned}
\text{humidity\_delta}(t) &= \text{rh\_supply}(t) - \text{rh\_return}(t) \\
\text{supply\_margin}(t) &= \text{t\_supply}(t) - \text{t\_saturation}(t) \\
\text{return\_margin}(t) &= \text{t\_return}(t) - \text{t\_saturation}(t)
\end{aligned}
```

Data Preparation: Moisture Gaps and Saturation Margins

``` r

library(dplyr)
library(tidyr)

moisture_gaps_eda <- hvac_valid |>
  arrange(timestamp) |>
  select(timestamp, rh_return, rh_supply, t_supply, t_return, t_saturation) |>
  mutate(
    humidity_delta = rh_supply - rh_return,
    supply_margin  = t_supply - t_saturation,
    return_margin  = t_return - t_saturation
  ) |>
  filter(!is.na(humidity_delta) & !is.na(supply_margin) & !is.na(return_margin))

moisture_long <- moisture_gaps_eda |>
  pivot_longer(
    cols      = c(humidity_delta, supply_margin, return_margin),
    names_to  = "metric",
    values_to = "value"
  ) |>
  mutate(
    metric = factor(
      metric,
      levels = c("humidity_delta", "supply_margin", "return_margin"),
      labels = c(
        "Humidity Delta (rh_supply - rh_return) [%]",
        "Supply Margin (t_supply - t_saturation) [\u00B0C]",
        "Return Margin (t_return - t_saturation) [\u00B0C]"
      )
    )
  )
```

Plot Code

``` r

library(ggplot2)

ggplot(moisture_long, aes(x = value, fill = metric)) +
  geom_histogram(bins = 150, color = "black", alpha = 0.8, linewidth = 0.1) +
  facet_wrap(~metric, scales = "free", ncol = 1) +
  scale_fill_manual(values = c("#0868ac", "#7bccc4", "#43a2ca")) +
  theme_bw(base_size = 12) +
  labs(
    title    = "Moisture Gaps and Saturation Margins",
    subtitle = "Distributions of engineered humidity and saturation relationships",
    x        = "Difference",
    y        = "Frequency"
  ) +
  theme(
    legend.position  = "none",
    strip.background = element_rect(fill = "#f0f0f0", color = "grey80"),
    strip.text       = element_text(face = "bold")
  )
```

![](isoRouting_files/figure-html/fig-moisture-gaps-1.png)

Figure 19: Distributions of the engineered moisture gaps: Humidity
Delta, Supply Margin, and Return Margin.

As shown in [Figure 19](#fig-moisture-gaps), the Humidity Delta
maintains a broadly positive distribution, reflecting an average trend
toward active humidification during winter operations. The Supply Margin
reveals multiple distinct operational clusters, notably including a
probability mass dropping into negative territory. The Return Margin
exhibits both negative and positive components, though its distribution
is less complex than that of the Supply Margin.

Providing the Isolation Forest with these engineered features allows it
to map different moisture regimes to geometric manifolds for anomaly
detection.

To determine if these moisture boundaries shift instantaneously or drift
over time, we apply the same Run Length Encoding (RLE) methodology
previously established for temperature.

Data Preparation: Moisture Gaps RLE Durations

``` r

library(dplyr)
library(tidyr)

# 1. Calculate the gaps and their 15m differences
moisture_rle_data <- hvac_valid |>
  arrange(timestamp) |>
  mutate(
    humidity_delta = rh_supply - rh_return,
    supply_margin  = t_supply - t_saturation,
    return_margin  = t_return - t_saturation
  ) |>
  mutate(
    hum_delta_diff  = humidity_delta - lag(humidity_delta),
    sup_margin_diff = supply_margin - lag(supply_margin),
    ret_margin_diff = return_margin - lag(return_margin)
  ) |>
  filter(!is.na(hum_delta_diff) & !is.na(sup_margin_diff) & !is.na(ret_margin_diff))

# 2. Helper function to compute RLE for a given vector
compute_rle <- function(diff_vec, threshold, var_name) {
  directions <- case_when(
    diff_vec > threshold  ~ "Increasing",
    diff_vec < -threshold ~ "Decreasing",
    TRUE                  ~ "Stable"
  )
  
  runs <- rle(directions)
  
  data.frame(
    variable   = var_name,
    state      = runs$values, length_15m = runs$lengths
  ) |>
    filter(state != "Stable") |>
    mutate(duration_hours = length_15m * 0.25)
}

# 3. Apply RLE to each gap
rle_hum <- compute_rle(moisture_rle_data$hum_delta_diff,  threshold = 0.1,  "Humidity Delta (%)")
rle_sup <- compute_rle(moisture_rle_data$sup_margin_diff, threshold = 0.05, "Supply Margin (\u00B0C)")
rle_ret <- compute_rle(moisture_rle_data$ret_margin_diff, threshold = 0.05, "Return Margin (\u00B0C)")

# Combine into one dataframe
all_runs <- bind_rows(rle_hum, rle_sup, rle_ret) |>
  mutate(
    variable = factor(
      variable,
      levels = c("Humidity Delta (%)", "Supply Margin (\u00B0C)", "Return Margin (\u00B0C)")
    )
  )

# 4. Compute maximum durations for text annotations
anno_df <- all_runs |>
  group_by(variable, state) |>
  summarise(
    max_hrs = max(duration_hours),
    .groups = "drop"
  ) |>
  mutate(label = paste0("Max:\n", max_hrs, " h"))
```

Plot Code

``` r

library(ggplot2)

ggplot(all_runs, aes(x = duration_hours, fill = state)) +
  geom_histogram(binwidth = 0.25, boundary = 0, color = "black", alpha = 0.8) +
  facet_grid(variable ~ state, scales = "free_y") +
  geom_text(
    data = anno_df,
    aes(x = Inf, y = Inf, label = label),
    inherit.aes = FALSE,
    hjust = 1.2, vjust = 1.5, fontface = "bold", size = 3.5, color = "grey30"
  ) +
  scale_fill_manual(values = c("Decreasing" = "#3b528b", "Increasing" = "#e35932")) +
  scale_x_continuous(breaks = seq(0, 15, by = 1)) +
  theme_bw(base_size = 12) +
  labs(
    title    = "Continuous Ramping Durations for Moisture Gaps",
    subtitle = "Histograms of consecutive increasing/decreasing trajectories",
    x        = "Continuous Duration (Hours)",
    y        = "Count of Occurrences"
  ) +
  theme(
    legend.position  = "none",
    strip.background = element_rect(fill = "#f0f0f0", color = "grey80"),
    strip.text       = element_text(face = "bold")
  )
```

![](isoRouting_files/figure-html/fig-moisture-gaps-rle-1.png)

Figure 20: Histograms of consecutive continuous ramping durations for
the engineered moisture gaps.

As demonstrated in [Figure 20](#fig-moisture-gaps-rle), while the
majority of shifts resolve rapidly, the system also undergoes continuous
moisture ramps stretching across several hours. Incorporating the
temporal history of these margins is essential to fully characterize
HVAC performance. This history is encoded via signed duration (run
length) and cumulative displacement:

``` math
\begin{aligned}
\text{humidity\_delta}(t) &= \text{rh\_supply}(t) - \text{rh\_return}(t) \\
\text{supply\_margin}(t) &= \text{t\_supply}(t) - \text{t\_saturation}(t) \\
\text{return\_margin}(t) &= \text{t\_return}(t) - \text{t\_saturation}(t)
\end{aligned}
```

``` math
\begin{aligned}
\Delta x_{15m}(t) &= x(t) - x(t-1) \\
\text{run\_length}_x(t) &= j \times \text{direction} \\
\text{displacement}_x(t) &= \sum_{i=0}^{j-1} \Delta x_{15m}(t-i)
\end{aligned}
```

where
$`x \in \{ \text{humidity\_delta, supply\_margin, return\_margin} \}`$
represents a given moisture gap, and $`j`$ represents the number of
consecutive 15-minute intervals moving in the same continuous direction.

### 4.6 Summary of Engineered Features

The feature engineering phase transforms the raw sensor logs into a
24-dimensional geometric manifold. The complete feature set is
summarized in the table below using standard mathematical notation.

[TABLE]

### 4.7 Ranking Feature Contributions

A valuable aspect of the `isoRouting` workflow is its computational
speed. We can take advantage of this efficiency to rank the individual
contribution of each of the 24 engineered features to the upper tail of
the anomaly score distribution ($`S \ge 0.50`$). Specifically, we
evaluate 24 leave-one-out subsets of 23 features each and compare their
upper-tail probability mass against the 24-feature baseline
(`obs_tail_mass_50`), categorizing each feature as follows:

- **Positive contribution (Tail Driver):** If removing a feature causes
  the proportion of high anomaly scores to *drop*
  ($`\mathbb{P}(S_{24} \ge 0.50) - \mathbb{P}(S_{-j} \ge 0.50) > 0`$),
  that feature actively helps the forest isolate extreme behaviors.
- **Negative contribution (Diluter):** If removing a feature causes the
  proportion of high scores to *increase*
  ($`\mathbb{P}(S_{24} \ge 0.50) - \mathbb{P}(S_{-j} \ge 0.50) < 0`$),
  that feature tends to compress the separation between anomalous and
  normal scores.

Data Preparation: Leave-One-Out Feature Ranking (24 Subsets of 23
Features)

``` r

library(dplyr)
library(isotree)
library(parallel)

mat_24 <- as.matrix(df_comp[, vars_24])

# Fit a 500-tree forest on each of the 24 subsets of 23 features
feature_rank_df <- parallel::mclapply(seq_along(vars_24), function(j) {
  sub_mat_23 <- mat_24[, -j, drop = FALSE]
  
  iso_23 <- isolation.forest(
    sub_mat_23, ntrees = 500, sample_size = 256,
    nthreads = 1L, seed = 42, missing_action = "fail"
  )
  sc_23   <- predict(iso_23, sub_mat_23, nthreads = 1L)
  tail_23 <- mean(sc_23 >= 0.50)
  
  tibble(
    Feature      = vars_24[j],
    tail_mass_23 = tail_23,
    delta_tail   = obs_tail_mass_50 - tail_23,
    Effect       = ifelse(obs_tail_mass_50 >= tail_23, "Tail Driver (+)", "Diluter (-)")
  )
}, mc.cores = n_cores) |> bind_rows()

rm(mat_24)
```

Plot Code: Individual Feature Contributions to Upper-Tail Mass

``` r

library(ggplot2)

ggplot(feature_rank_df, aes(x = reorder(Feature, delta_tail), y = delta_tail, color = Effect)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_segment(aes(xend = Feature, y = 0, yend = delta_tail), linewidth = 0.8) +
  geom_point(size = 2.4) +
  coord_flip() +
  scale_color_manual(values = c("Diluter (-)" = "#f8766d", "Tail Driver (+)" = "#00bfc4")) +
  labs(
    title = "Individual Feature Contributions to Upper-Tail Probability Mass",
    subtitle = sprintf("Baseline 24-feature tail mass P(S >= 0.50) = %.4f", obs_tail_mass_50),
    x = "Omitted Feature (23 Remaining)",
    y = expression(Delta ~ "Tail Probability Mass: " ~ P(S[24] >= 0.50) - P(S[-j] >= 0.50)),
    color = "Feature Role"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(size = 11),
    plot.subtitle = element_text(size = 9)
  )
```

![](isoRouting_files/figure-html/fig-feature-ranking-1.png)

Figure 21: Change in upper-tail probability mass (P(S \>= 0.50)) when
each of the 24 features is removed one at a time.

[Figure 21](#fig-feature-ranking) shows that 20 out of the 24 engineered
features actively contribute to high anomaly scores in the baseline
ensemble. This simple leave-one-out diagnostic illustrates how
`isoRouting` can be used to quickly audit the marginal contribution of
each candidate feature.

Next, we proceed with the full set of 24 engineered features to extract
and route anomaly archetypes.

## 5 Archetype Extraction with Engineered Features

We now utilize the 24 engineered features to extract fault archetypes.

### 5.1 Engine Initialization

We initialize the engine with the engineered-feature YAML configuration
and ingest the time course. To avoid scoring the 6-month summer gap as
an anomaly, we split the data into `baseline_telemetry` and
`stream_telemetry` using the `major_gap_idx` index calculated during
[initial data validation](#data-split-and-validation).

Initialize Engine and Split Data

``` r

library(dplyr)
library(lubridate)
library(isoRouting)

# 1. Load the package data and configure the engine
data("hvac_features", package = "isoRouting")
config_engineered <- system.file(
  "extdata", "engineered_features.yaml",
  package = "isoRouting",
  mustWork = TRUE
)
engine_engineered <- new("DiagnosticEngine", config_path = config_engineered)
engine_engineered <- ingest_time_course(engine_engineered, data = hvac_features)

# 2. Retrieve the validated telemetry mapped by the new YAML
hvac_valid_eng <- get_time_course(engine_engineered)

# 3. Bucket 1: Pre-Gap (~40% of data) for baseline archetype extraction
baseline_telemetry <- hvac_valid_eng |> 
  slice(1:major_gap_idx)

# 4. Bucket 2: Post-Gap (~60% of data) for predictive routing evaluation
stream_telemetry <- hvac_valid_eng |> 
  slice((major_gap_idx + 1):n())
```

### 5.2 Isolation Forest Training and Score Distribution

Next, we fit the Isolation Forest on `baseline_telemetry`. The engine
pulls the ensemble size (`ntrees`: 500) and sample size (`sample_size`:
256) from the YAML configuration.

Fit Isolation Forest

``` r

library(dplyr)

# 1. Initialize a baseline-specific engine and ingest only the Winter 2019-2020 data
engine_baseline <- new("DiagnosticEngine", config_path = config_engineered)
engine_baseline <- ingest_time_course(engine_baseline, data = baseline_telemetry)

# 2. Fit the Isolation Forest and extract anomalies 
engine_baseline <- extract_anomalies(engine_baseline)

# 3. Retrieve the scores for the entire baseline dataset
baseline_scores <- stats::predict(engine_baseline@model, engine_baseline@feature_matrix)

baseline_scored <- baseline_telemetry |>
  mutate(anomaly_score = baseline_scores)
```

Plot Score Distribution

``` r

library(ggplot2)

ggplot(baseline_scored, aes(x = anomaly_score)) +
  geom_histogram(bins = 100, fill = "#4c72b0", color = "black", alpha = 0.8, linewidth = 0.1) +
  theme_bw(base_size = 12) +
  labs(
    title = "Anomaly Score Distribution",
    subtitle = "Engineered features (Baseline: Winter 2019-2020)",
    x = "Anomaly Score",
    y = "Frequency"
  )
```

![](isoRouting_files/figure-html/fig-engineered-if-dist-1.png)

Figure 22: Distribution of Isolation Forest anomaly scores with the 24
engineered features.

As shown in [Figure 22](#fig-engineered-if-dist), most baseline
observations fall below an anomaly score of 0.50, and the upper tail
exhibits two distinct bumps around 0.52 and 0.65. As done with the naive
configuration, we use `evaluate_k_stability` to explore anomaly
thresholds by varying the number $`N`$ of top-scoring observations
retained.

### 5.3 Threshold Diagnostics

We run `evaluate_k_stability` to compute the diagnostic profiles across
candidate anomaly thresholds.

Run evaluate_k_stability

``` r

# Sweep based on size (N)
stability_curve_engineered <- evaluate_k_stability(
  engine_baseline, 
  max_N = 800, 
  min_N = 20, 
  nb_steps = 61, 
  max_k = 10
)
```

We then plot the profiles using the [previously defined
wrapper](#stability-ggplot-target).

Plot Code

``` r

# Generate the plot using the previously defined wrapper function
fig_engineered <- plot_topological_stability(
  stability_curve_engineered,
  plot_title = "Anomaly Threshold Diagnostics with Engineered Features",
  plot_subtitle = "Optimal cluster number (k), distance heterogeneity (D), and variable dependency breaks (LID)."
)

print(fig_engineered)
```

![](isoRouting_files/figure-html/fig-engineered-evaluate-stability-1.png)

Figure 23: Diagnostic scores across anomaly thresholds (20 \<= N \<=
800).

[Figure 23](#fig-engineered-evaluate-stability) shows that distance
heterogeneity ($`D`$) peaks between thresholds $`0.59`$ and $`0.61`$.
Within this interval, Local Intrinsic Dimensionality (LID) remains
elevated before beginning an overall decline.

As done with the naive configuration, we verify that the observed $`D`$
and LID values differ from random expectations by sampling sets of $`N`$
observations independently of their anomaly scores.

Simulate Engineered Controls

``` r

# Generate control quantiles using the engineered engine
lid_control_engineered <- simulate_lid_control(engine_baseline, N = n_sequence, iterations = 100)
dip_control_engineered <- simulate_dip_control(engine_baseline, N = n_sequence, iterations = 100)
```

Plot Code

``` r

fig_dip_null_eng <- plot_baseline_profile(
  dip_control_engineered,
  line_color = "#009E73", 
  plot_title = "Engineered Control: Hartigan's D",
  plot_subtitle = "Expected distance heterogeneity.",
  y_label = "Hartigan's D"
)
print(fig_dip_null_eng)
```

![](isoRouting_files/figure-html/fig-engineered-control-dip-1.png)

Figure 24: Simulated control bounds for Hartigan’s D applied to the
engineered feature matrix.

Plot Code

``` r

fig_lid_null_eng <- plot_baseline_profile(
  lid_control_engineered,
  line_color = "#CC79A7", 
  plot_title = "Engineered Control: LID",
  plot_subtitle = "Expected structural dimensionality.",
  y_label = "LID"
)
print(fig_lid_null_eng)
```

![](isoRouting_files/figure-html/fig-engineered-control-lid-1.png)

Figure 25: Simulated control bounds for LID applied to the engineered
feature matrix.

In the engineered diagnostic profile
([Figure 23](#fig-engineered-evaluate-stability)), Hartigan’s $`D`$
reaches approximately $`0.045`$ near $`T = 0.60`$, whereas the 95th
percentile of the null control
([Figure 24](#fig-engineered-control-dip)) remains below $`0.02`$. This
confirms that the observed multimodality reflects distinct anomaly
states rather than an artifact of applying Hartigan’s $`D`$ to pairwise
distances.

The LID control ([Figure 25](#fig-engineered-control-lid)) provides
similar confirmation: random subsets fluctuate between $`20`$ and $`22`$
dimensions (with a lower bound near $`15`$), whereas the anomaly subset
drops from roughly $`10.5`$ to $`8`$ dimensions at $`T = 0.60`$.

Based on both diagnostics, we select $`T = 0.60`$ as the anomaly
threshold.

### 5.4 Medoid Extraction

We now extract the cluster medoids (representative anomalies) at
$`T = 0.60`$.

Extract Archetypes at T = 0.6

``` r

# 1. Isolate the top anomalies right after Hartigan's D peak
engine_baseline <- extract_medoids(engine_baseline, threshold = 0.6)

# 2. Retrieve the extracted physical archetypes (medoids)
medoids_df <- get_medoids(engine_baseline)

# 3. Print the calibrated k-value
cat("Calibrated k at threshold = 0.6:", engine_baseline@optimal_k, "\n")
```

    Calibrated k at threshold = 0.6: 3 

At $`T = 0.60`$, maximizing the global silhouette score yields $`k = 4`$
clusters.

Next, we plot the trajectories of the four medoids using the [previously
defined wrapper](#medoids-ggplot-target), displaying the
`context_variables` specified in the YAML configuration.

Plot Code

``` r

# Retrieve the 10 context variables defined in the YAML
schema <- get_features(engine_baseline)
context_vars <- schema$context_variables

# Generate the plot
fig_medoids_comprehensive <- plot_medoid_trajectories(
  engine_baseline,
  plot_title = "Trajectories of the Four Archetypes at T = 0.6",
  plot_subtitle = "Trajectories of the context variables.",
  label_style = "numeric",
  vars_to_plot = context_vars
)

print(fig_medoids_comprehensive)
```

![](isoRouting_files/figure-html/fig-engineered-comprehensive-medoids-1.png)

Figure 26: Time course of the four anomaly archetypes extracted at T =
0.60.

[Figure 26](#fig-engineered-comprehensive-medoids) reveals four distinct
signatures:

- **Archetype 1:** Characterized by a dip in `t_supply` (and
  `t_saturation`) alongside a simultaneous rise in `rh_supply` around
  $`t = 0`$, while `t_return`, `rh_return`, `sp_return` (held near
  $`18.5^\circ\text{C}`$), and outdoor conditions remain stable. Because
  `power` ($`\approx 3`$) and `energy` ($`\approx 7\text{–}8`$) stay
  steady at a medium operating level rather than stepping up or down,
  this profile reflects a brief cooling and moisture disturbance in the
  supply air under constant electrical load.
- **Archetype 2:** Represents a system startup. At $`t = 0`$, `power`
  and `energy` step up sharply from near zero, accompanied by rising
  `t_supply` and `t_return` and falling `rh_supply` and `rh_return` as
  the air is heated without added moisture. Setpoint and outdoor
  variables remain constant.
- **Archetype 3:** Captures an abrupt thermal surge under steady high
  load. At $`t = 0`$, `t_supply` (and `t_saturation`) spikes sharply and
  remains elevated while `rh_supply` drops, even though `power` holds
  flat near its upper level ($`\approx 5`$) and `energy` stays elevated
  ($`\approx 12\text{–}15`$). This sudden jump in thermal output without
  a corresponding step in electrical input could reflect a delayed
  heat-delivery event or an external mechanical/valve transition.
- **Archetype 4:** Represents a system shutdown. At $`t = 0`$, `power`
  and `energy` drop sharply to zero, initiating a steady decay in
  `t_supply` and `t_return` alongside a steady rise in `rh_supply` and
  `rh_return`, while the setpoint and outdoor conditions remain largely
  stable. To quantify which features drive each archetype, `isoRouting`
  implements Leave-One-Covariate-Out (LOCO) ablation via method
  `ablate_features`. For each medoid, the method replaces one target
  variable at a time with its global median, recomputes the anomaly
  score, and ranks features by the resulting score drop.

Run Ablation Tests

``` r

ablation_results <- ablate_features(engine_baseline)
```

Define Ablation Plot Wrapper

``` r

library(ggplot2)
library(dplyr)

# Reusable ablation plotting wrapper
plot_ablation_importance <- function(ablation_df, top_n = 5, plot_title, plot_subtitle) {
  
  # Filter to Top N drivers per cluster and retain raw variable names
  plot_data <- ablation_df |>
    group_by(cluster) |>
    slice_head(n = top_n) |>
    ungroup() |>
    mutate(
      # Create a unique factor for faceted reordering using the raw variable name
      var_ordered = factor(paste(cluster, variable, sep = "__"))
    ) |>
    # Reorder based on the magnitude of the score drop
    mutate(var_ordered = reorder(var_ordered, score_drop))
  
  # Generate the plot
  p <- ggplot(plot_data, aes(x = score_drop, y = var_ordered, fill = cluster)) +
    geom_col(color = "black", linewidth = 0.3, alpha = 0.8) +
    facet_wrap(~cluster, scales = "free_y") +
    # Strip the cluster prefix to display just the raw variable name
    scale_y_discrete(labels = function(x) gsub(".*__", "", x)) +
    scale_fill_viridis_d(option = "turbo") +
    theme_bw(base_size = 12) +
    labs(
      title = plot_title,
      subtitle = plot_subtitle,
      x = "Anomaly Score Drop (Contribution Magnitude)",
      y = "Engineered Feature (Raw)"
    ) +
    theme(
      legend.position = "none",
      strip.background = element_rect(fill = "#f0f0f0", color = "grey80"),
      strip.text = element_text(face = "bold")
    )
  
  return(p)
}
```

Plot Code

``` r

fig_ablation <- plot_ablation_importance(
  ablation_results, 
  top_n = 5,
  plot_title = "Medoid Interpretation via Feature Ablation",
  plot_subtitle = "Decrease in anomaly score when feature is reverted to its global median"
)

print(fig_ablation)
```

![](isoRouting_files/figure-html/fig-ablation-results-1.png)

Figure 27: Top 5 engineered features driving the anomaly score for each
medoid archetype, ranked by LOCO ablation.

The LOCO ablation rankings ([Figure 27](#fig-ablation-results)) confirm
the visual trajectory analysis:

- **Archetype 1:** Driven primarily by moisture features
  (`d_humidity_delta_15m` and `humidity_delta`), with no power features
  among the top contributors, confirming a supply-air cooling/moisture
  disturbance under steady power.
- **Archetype 2:** Led by `dw_power`, followed by thermal and energy
  step changes, consistent with a system startup.
- **Archetype 3:** Dominated by thermal step changes and saturation
  margins (`d_t_supply_15m`, `d_supply_margin_15m`) without power
  contributions, confirming a thermal surge decoupled from any step
  change in electrical power.
- **Archetype 4:** Driven by shifts in saturation margins
  (`d_supply_margin_15m`, `displacement_return_margin`) and short-term
  temperature derivatives, matching a system shutdown.

### 5.5 Forensic Ledger

Once the cluster count is calibrated and medoids are extracted, we lock
in the baseline using
[`commit_ledger()`](https://joelrmath.github.io/isoRouting/reference/commit_ledger.md).
This method assigns every historical anomaly above the threshold to its
nearest medoid based on Isolation Forest tree-assignment Hamming
distance.

Commit Baseline Ledger

``` r

# Lock the baseline and map all historical anomalies
engine_baseline <- commit_ledger(engine_baseline)

# Extract the flat dataframe for analysis
baseline_ledger <- get_ledger(engine_baseline)
head(baseline_ledger[, 1:4], 10)
```

    # A tibble: 10 × 4
       anomaly_cluster cluster_rank topological_distance timestamp
       <chr>                  <int>                <dbl> <dttm>
     1 Cluster_1                  1                0     2019-10-16 06:45:00
     2 Cluster_1                  2                0.214 2019-10-17 06:45:00
     3 Cluster_1                  3                0.256 2019-10-18 06:30:00
     4 Cluster_1                  4                0.372 2019-10-15 05:30:00
     5 Cluster_1                  5                0.374 2019-10-17 07:15:00
     6 Cluster_1                  6                0.428 2019-10-15 07:15:00
     7 Cluster_1                  7                0.446 2019-11-06 11:30:00
     8 Cluster_2                  1                0     2020-01-16 07:15:00
     9 Cluster_2                  2                0.192 2020-01-18 07:15:00
    10 Cluster_2                  3                0.206 2020-01-04 07:15:00

Only the first four columns are shown above. `cluster_rank` orders
anomalies by their distance to the cluster medoid (`1` denotes the
medoid itself). The ledger also retains all target and context variables
for every observation scoring above the threshold, enabling direct
cluster summaries:

Summarize Ledger

``` r

library(dplyr)
library(knitr)

ledger_summary <- baseline_ledger |>
  group_by(anomaly_cluster) |>
  summarise(
    Total_Occurrences = n(),
    First_Seen        = min(as.Date(timestamp)),
    Last_Seen         = max(as.Date(timestamp)),
    Median_Score      = round(median(anomaly_score), 3),
    Max_Distance      = round(max(topological_distance), 3)
  ) |>
  arrange(desc(Total_Occurrences))

kable(ledger_summary, caption = "Summary of historical anomaly archetypes.")
```

| anomaly_cluster | Total_Occurrences | First_Seen | Last_Seen | Median_Score | Max_Distance |
|:---|---:|:---|:---|---:|---:|
| Cluster_3 | 102 | 2019-10-18 | 2020-04-06 | 0.640 | 0.632 |
| Cluster_2 | 17 | 2019-10-17 | 2020-03-10 | 0.616 | 0.836 |
| Cluster_1 | 7 | 2019-10-15 | 2019-11-06 | 0.609 | 0.446 |

Summary of historical anomaly archetypes. {.table .caption-top}

`Max_Distance` defines the **radius** of each cluster—the maximum forest
distance between its medoid (`topological_distance = 0`) and its
members. Later, we use these cluster radii to route sub-threshold
observations and flag novel anomaly types in new data.

First, we examine the cumulative occurrence of each archetype over time
at $`T = 0.60`$.

Data Preparation: Cumulative Archetype Occurrences

``` r

library(dplyr)

cumulative_ledger <- baseline_ledger |>
  arrange(timestamp) |>
  group_by(anomaly_cluster) |>
  mutate(cumulative_count = row_number()) |>
  ungroup()
```

Plot Code

``` r

library(ggplot2)

plot_data <- cumulative_ledger |>
  arrange(anomaly_cluster == "Cluster 4", timestamp)

ggplot(plot_data, aes(x = timestamp, y = cumulative_count, color = anomaly_cluster)) +
  geom_step(linewidth = 1.2, alpha = 0.8) +
  geom_point(size = 2, alpha = 0.9) + # Ensures single-occurrence events are visible
  scale_color_viridis_d(option = "turbo") +
  theme_bw(base_size = 12) +
  labs(
    title    = "Cumulative Frequency of Fault Archetypes (Baseline Period)",
    subtitle = "Accelerating curves would indicate progressive mechanical degradation",
    x        = "Timeline",
    y        = "Cumulative Occurrences",
    color    = "Archetype"
  ) +
  theme(
    legend.position  = "bottom",
    panel.grid.minor = element_blank()
  )
```

![](isoRouting_files/figure-html/fig-cumulative-faults-1.png)

Figure 28: Cumulative frequency of the four fault archetypes across the
baseline period.

This cumulative profile tests for progressive wear-and-tear faults,
which would manifest as upward-curving trajectories (an increasing
occurrence rate over time). [Figure 28](#fig-cumulative-faults) shows no
progressive degradation:

- **Cluster 4:** Occurs once in January, consistent with an isolated
  system shutdown.
- **Cluster 1:** Appears only during autumn and flatlines by December,
  pointing to a seasonal moisture disturbance.
- **Cluster 3:** Accumulates primarily during the coldest winter months,
  matching its signature of unpowered `t_supply` surges.
- **Cluster 2:** The most frequent archetype, steepening during peak
  winter (December through February) before tapering off in spring.

To investigate why Cluster 2 accumulates steadily during winter, we plot
archetype occurrences by both date and time of day.

Data Preparation: Extract Date and Time of Day

``` r

library(dplyr)
library(lubridate)
library(hms)

scatter_data <- baseline_ledger |>
  mutate(
    date        = as.Date(timestamp),
    time_of_day = as_hms(timestamp)
  )
```

Plot Code

``` r

library(ggplot2)

ggplot(scatter_data, aes(x = date, y = time_of_day, color = anomaly_cluster)) +
  # Map size to distance. Smaller distance = larger point (closer to medoid)
  geom_point(aes(size = topological_distance), alpha = 0.6) +
  scale_size_continuous(
    trans = "reverse", 
    range = c(1, 6),
    name  = "Topological Distance\n(Larger = closer to medoid)"
  ) +
  scale_y_time(breaks = scales::breaks_width("4 hours")) +
  scale_color_viridis_d(option = "turbo", guide = "none") +
  facet_wrap(~anomaly_cluster, ncol = 2) +
  theme_bw(base_size = 12) +
  labs(
    title    = "Dates and Times of Archetypes",
    subtitle = "Y-axis isolates time of day; Point size reflects proximity to the medoid",
    x        = "Date",
    y        = "Time of Day"
  ) +
  theme(
    strip.background = element_rect(fill = "#f0f0f0", color = "grey80"),
    strip.text       = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )
```

![](isoRouting_files/figure-html/fig-date-time-scatter-1.png)

Figure 29: Occurrence dates and times of day for each fault archetype.

[Figure 29](#fig-date-time-scatter) clarifies the operational context of
each cluster:

- **Cluster 2:** Occurs strictly around 5:00 AM. Its winter steepening
  reflects the morning heating demand required to bring a cold building
  up to setpoint.
- **Cluster 1:** Also clusters in the early morning hours, but only
  during autumn. This aligns with morning startups coinciding with
  autumn humidity and dew-point swings before drier winter air arrives.
- **Cluster 3:** Occurs across the day (around 7:00 AM, 2:00 PM, and
  4:00 PM). This lack of schedule dependence fits a mechanical
  issue—such as a leaking heating valve or damper—triggered by varying
  thermal loads.
- **Cluster 4:** Appears once in the late afternoon, consistent with an
  isolated shutdown or manual override outside routine morning
  transitions.

Next, we use the cluster radii to examine lower-scoring anomalies.

### 5.6 Sub-Threshold Anomaly Tracking via Cluster Radii

Analyzing only observations above $`T = 0.60`$ focuses on severe fault
manifestations, whereas early precursors or gradual mechanical wear may
develop below that cutoff. To track sub-threshold behavior, we use the
cluster radii (`Max_Distance`) established at $`T = 0.60`$ as filters.

The
[`route_time_course()`](https://joelrmath.github.io/isoRouting/reference/route_time_course.md)
method computes the forest Hamming distance between every observation in
the scored time course
([`get_scored_time_course()`](https://joelrmath.github.io/isoRouting/reference/get_scored_time_course.md))
and each medoid. Any observation falling within a cluster’s radius is
assigned to that archetype regardless of its anomaly score, while
observations outside all four radii are labeled `"Background"`.

Route Full Time Course

``` r

library(dplyr)

# Route the full time course using cluster radii
routed_timeline <- route_time_course(engine_baseline)
print(table(routed_timeline$archetype_bucket))
```


    Background  Cluster 1  Cluster 2  Cluster 3
         16182         11        241        108 

Route Full Time Course

``` r

# Retain all observations assigned to the fault archetypes
routed_archetypes <- subset(routed_timeline, archetype_bucket != "Background")
```

Plot Code

``` r

library(ggplot2)

ggplot(routed_archetypes, aes(x = timestamp, y = anomaly_score, color = archetype_bucket)) +
  geom_point(alpha = 0.8, size = 2) +
  geom_smooth(
    method = "gam", formula = y ~ s(x, bs = "cs"), 
    color = "black", linewidth = 1.2
  ) +
  geom_hline(yintercept = 0.6, linetype = "dashed", color = "red") +
  facet_wrap(~archetype_bucket, ncol = 2) +
  scale_color_viridis_d(option = "turbo", guide = "none") +
  theme_bw(base_size = 12) +
  labs(
    title    = "Temporal Evolution of Archetype Anomaly Scores",
    subtitle = "Archetypes bounded by their maximum baseline forest distance (cluster radius)",
    x        = "Timeline",
    y        = "Anomaly Score"
  ) +
  theme(strip.background = element_rect(fill = "#f0f0f0"))
```

![](isoRouting_files/figure-html/fig-routed-timeline-1.png)

Figure 30: Temporal evolution of anomaly scores for all observations
falling within each archetype’s cluster radius. The red dashed line
marks the T = 0.60 threshold; solid black lines and grey bands represent
Generalized Additive Model (GAM) smoothers and their 95% confidence
intervals.

[Figure 30](#fig-routed-timeline) plots all baseline observations
captured within each medoid’s radius (excluding `"Background"` points).
The red dashed line marks the $`T = 0.60`$ extraction cutoff, while the
black curves and grey bands show Generalized Additive Model (GAM) cubic
regression spline trends and their 95% confidence intervals.

This view captures system behavior across both high- and low-score
regimes without altering the cluster definitions:

- **Effect of a Higher Threshold ($`T > 0.60`$):** Above $`T = 0.64`$,
  Cluster 1 (peaking below $`0.64`$) and Cluster 4 ($`0.605`$)
  disappear, leaving only the extreme tails of Clusters 2 and 3.
- **Cluster 1:** Exhibits a tight band of sub-threshold precursors
  (scores between $`0.49`$ and $`0.60`$) during the same autumn window
  as its above-threshold points, with a flat mean trend near $`0.585`$.
- **Cluster 2:** Follows a seasonal arch. Mild occurrences
  ($`0.50\text{--}0.58`$) appear in November before the GAM trend
  crosses $`0.60`$ in December, plateaus near $`0.64`$ during peak
  winter heating (January–February), and subsides in spring. Because the
  trend declines as outdoor temperatures warm, it reflects seasonal
  heating load rather than progressive wear.
- **Cluster 3:** Most observations sharing this unpowered thermal-surge
  signature sit below $`0.60`$. Its GAM trend remains below the cutoff
  all winter (drifting from $`0.55`$ down to $`0.52`$ by April),
  confirming that the fault does not worsen over time.
- **Cluster 4:** Because this singleton cluster has a radius of $`0`$,
  no sub-threshold observations fall within its boundary and no trend
  curve is fitted.

## 6 Predictive Routing and Novelty Detection on Streaming Telemetry

Once the baseline archetypes and their cluster radii (`@cluster_radii`)
are locked inside `engine_baseline`, the `DiagnosticEngine` can route
new observations without retraining the Isolation Forest or re-running
hierarchical clustering.

When new data arrive,
[`predict_stream()`](https://joelrmath.github.io/isoRouting/reference/predict_stream.md)
projects each observation through the frozen baseline forest (`@model`),
extracts its terminal leaf-node signature (`type = "tree_num"`), and
computes its proportional Hamming distance to each cached medoid
signature (`@baseline_signatures`). Each observation is then classified
by combining **forest distance** and **anomaly score**:

1.  **Known Fault Archetype (`Cluster 1` … `Cluster k`):** The
    observation’s Hamming distance to its nearest medoid falls within
    that cluster’s baseline radius ($`d \le R_c`$).
2.  **Background (`Background`):** The observation falls outside all
    cluster radii ($`d > R_c`$) and its anomaly score remains below the
    baseline threshold ($`S < 0.60`$).
3.  **Novel Anomaly (`Novel Anomaly`):** The observation exceeds the
    anomaly score threshold ($`S \ge 0.60`$) **and** falls outside the
    radius of every known medoid ($`d > R_c`$). This flags an unseen
    fault mode that did not occur during the baseline period.

### 6.1 Routing the Incoming Stream

Data Preparation: Route and Summarize Streaming Telemetry

``` r

library(dplyr)

# Route unseen streaming telemetry using the locked baseline engine
stream_routed <- predict_stream(engine_baseline, new_data = stream_telemetry)

# Lookup vector of baseline cluster radii (returns NA for Background and Novel Anomaly)
radii_lookup <- engine_baseline@cluster_radii

# Summarize the routed states
stream_summary <- stream_routed |>
  group_by(predicted_state) |>
  summarise(
    Occurrences     = n(),
    Median_Score    = round(median(anomaly_score, na.rm = TRUE), 3),
    Max_Score       = round(max(anomaly_score, na.rm = TRUE), 3),
    Median_Distance = round(median(distance_to_archetype, na.rm = TRUE), 3),
    Cluster_Radius  = round(unname(radii_lookup[first(predicted_state)]), 3),
    .groups         = "drop"
  ) |>
  arrange(desc(Occurrences))
```

Table Code

``` r

library(knitr)

kable(
  stream_summary,
  caption = "Summary of streaming telemetry routed across baseline archetypes and novelty bounds."
)
```

| predicted_state | Occurrences | Median_Score | Max_Score | Median_Distance | Cluster_Radius |
|:---|---:|---:|---:|---:|---:|
| Background | 16377 | 0.374 | 0.592 | 0.910 | NA |
| Cluster 2 | 128 | 0.525 | 0.646 | 0.773 | 0.836 |
| Cluster 3 | 105 | 0.611 | 0.701 | 0.460 | 0.632 |
| Novel Anomaly | 23 | 0.641 | 0.679 | 0.674 | NA |
| Cluster 1 | 1 | 0.590 | 0.590 | 0.372 | 0.446 |

Table 6: Summary of streaming telemetry routed across baseline
archetypes and novelty bounds.

[Table 6](#tbl-predict-stream) summarizes the classification of the
$`16,634`$ post-gap streaming observations:

- **Background** ($`16,451`$ occurrences): Nearly $`98.9\%`$ of the
  incoming stream remains below $`T = 0.60`$ (maximum score $`0.599`$)
  and sits outside the baseline cluster radii (median Hamming distance
  $`0.914`$).
- **Known Archetypes** (`Cluster 2`, `Cluster 3`, `Cluster 1`): A total
  of $`166`$ observations fall within the radius ($`d \le R_c`$) of an
  established medoid. Consistent with the winter baseline period,
  `Cluster 2` (morning heating startup) dominates with $`114`$
  occurrences, followed by `Cluster 3` (unpowered thermal surge, $`49`$
  occurrences) and `Cluster 1` (autumn moisture disturbance, $`3`$
  occurrences). Because routing uses cluster radii rather than a score
  cutoff,
  [`predict_stream()`](https://joelrmath.github.io/isoRouting/reference/predict_stream.md)
  also captures sub-threshold occurrences of known faults (such as
  `Cluster 3` with a median score of $`0.549`$). `Cluster 4` records
  zero matches because its baseline singleton radius is $`R_4 = 0`$.
- **Novel Anomaly** ($`17`$ occurrences): Seventeen observations exceed
  $`T = 0.60`$ (median score $`0.643`$, maximum $`0.684`$) while falling
  outside the radius of every baseline medoid (median distance
  $`0.746`$).

### 6.2 Isolating and Clustering Novel Anomalies

Rather than pooling historical and streaming anomalies together—which
allows frequent faults like `Cluster 2` to dominate the distance
matrix—we keep the locked baseline archetypes and pass `stream_routed`
directly to method
[`isolate_novel_anomalies()`](https://joelrmath.github.io/isoRouting/reference/isolate_novel_anomalies.md).

This method branches `engine_baseline` onto the $`17`$`Novel Anomaly`
observations, computes their pairwise Hamming distances using the frozen
baseline forest, selects the optimal number of novel sub-clusters via
DIANA and global silhouette width, extracts their $`\pm 2`$-hour medoid
windows, and commits a dedicated ledger.

Data Preparation: Isolate and Summarize Novel Anomalies

``` r

library(dplyr)

# Branch a novel DiagnosticEngine onto the 17 Novel Anomaly observations
engine_novel <- isolate_novel_anomalies(engine_baseline, stream_routed, min_k = 2, max_k = 6)

# Inspect the global silhouette profile across k = 2..6
print(engine_novel@k_metrics)
```

      k global_silhouette
    1 2         0.1975804
    2 3         0.3312827
    3 4         0.4634319
    4 5         0.4352527
    5 6         0.4065283

Data Preparation: Isolate and Summarize Novel Anomalies

``` r

# Extract and summarize the novel forensic ledger
novel_ledger <- get_ledger(engine_novel)

novel_summary <- novel_ledger |>
  group_by(anomaly_cluster) |>
  summarise(
    Total_Occurrences = n(),
    First_Seen        = min(as.Date(timestamp)),
    Last_Seen         = max(as.Date(timestamp)),
    Median_Score      = round(median(anomaly_score), 3),
    Max_Distance      = round(max(topological_distance), 3),
    .groups           = "drop"
  )
```

Evaluating the global silhouette width across $`k \in [2, 6]`$
identifies a peak at $`k = 4`$ ($`\text{Global Silhouette} = 0.527`$),
partitioning the $`17`$ novel events into four sub-clusters. Because
`engine_novel` is a standard `DiagnosticEngine` object, we summarize its
ledger using
[`get_ledger()`](https://joelrmath.github.io/isoRouting/reference/get_ledger.md).

Table Code

``` r

library(knitr)

kable(
  novel_summary,
  caption = "Summary of the 17 novel anomalies partitioned into k = 4 DIANA sub-clusters (Global Silhouette = 0.527)."
)
```

| anomaly_cluster | Total_Occurrences | First_Seen | Last_Seen | Median_Score | Max_Distance |
|:---|---:|:---|:---|---:|---:|
| Cluster_1 | 1 | 2020-10-16 | 2020-10-16 | 0.615 | 0.000 |
| Cluster_2 | 9 | 2020-10-27 | 2021-03-17 | 0.628 | 0.544 |
| Cluster_3 | 6 | 2020-11-23 | 2020-11-27 | 0.652 | 0.518 |
| Cluster_4 | 7 | 2021-02-27 | 2021-03-20 | 0.659 | 0.362 |

Table 7: Summary of the 17 novel anomalies partitioned into k = 4 DIANA
sub-clusters (Global Silhouette = 0.527).

[Table 7](#tbl-novel-subclusters) shows a clear seasonal split across
the four novel sub-clusters:

- **Late-Autumn Modes** (`Cluster_1` and `Cluster_2`): Both occur within
  a five-day window in late November 2020 (`2020-11-23` to
  `2020-11-27`), with $`6`$ and $`3`$ occurrences, respectively.
- **Late-Winter Modes** (`Cluster_3` and `Cluster_4`): Both emerge
  between late February and mid-March 2021 (`2021-02-27` to
  `2021-03-19`), with $`6`$ occurrences in `Cluster_3` (median score
  $`0.664`$) and $`2`$ occurrences in `Cluster_4` (`2021-03-13` to
  `2021-03-17`).

### 6.3 Trajectories and Feature Ablation of Novel Archetypes

Because `engine_novel` stores the extracted $`\pm 2`$-hour medoid
windows and baseline feature matrix, we pass it directly to the
previously defined [medoid plotting wrapper](#medoids-ggplot-target).

Data Preparation: Extract Context Variables for Novel Medoids

``` r

context_vars <- get_features(engine_novel)$context_variables
```

Plot Code

``` r

fig_novel_medoids <- plot_medoid_trajectories(
  engine_novel,
  plot_title    = "Trajectories of the Four Novel Sub-Clusters (Streaming Telemetry)",
  plot_subtitle = "Trajectories of the context variables across +/- 2 hour windows.",
  label_style   = "numeric",
  vars_to_plot  = context_vars
)

print(fig_novel_medoids)
```

![](isoRouting_files/figure-html/fig-novel-medoids-trajectories-1.png)

Figure 31: Time-course trajectories of the context variables for the
four novel anomaly sub-clusters extracted from the streaming telemetry.

[Figure 31](#fig-novel-medoids-trajectories) shows how the four novel
sub-clusters compare to the baseline archetypes:

- **Novel Archetype 1 ($`n = 6`$):** Exhibits a one-hour surge in
  `power` ($`0 \to 5\text{ kW}`$) and `energy` accompanied by opposing
  temperature shifts. Unlike a normal heating cycle, `t_supply` dips
  from $`30^\circ\text{C}`$ to $`24^\circ\text{C}`$ (with a spike in
  `rh_supply`) while `t_return` rises from $`18^\circ\text{C}`$ to
  $`21^\circ\text{C}`$ before reverting when power returns to zero.
- **Novel Archetype 2 ($`n = 3`$):** Resembles Baseline Archetype 3 in
  that `t_supply` surges from $`17^\circ\text{C}`$ to
  $`30^\circ\text{C}`$ (driving `rh_supply` down from $`45\%`$ to
  $`30\%`$) while `power` and `energy` remain near zero. Here, however,
  the surge is sustained and followed by oscillations in `t_saturation`
  ($`17^\circ\text{C}\text{--}21^\circ\text{C}`$).
- **Novel Archetypes 3 ($`n = 6`$) and 4 ($`n = 2`$):** Both show a
  sustained step-up in `power` ($`0 \to 5\text{ kW}`$) and `energy` at
  $`t = 0`$, similar to Baseline Archetype 2. However, whereas Baseline
  Archetype 2 drove simultaneous increases in `t_supply` and `t_return`,
  here `t_supply` and `t_saturation` drop at $`t = 0`$—sharply in Novel
  Archetype 3 (`sp_return` $`\approx 19.5^\circ\text{C}`$, with
  `t_saturation` falling from $`19^\circ\text{C}`$ to
  $`14^\circ\text{C}`$) and more moderately in Novel Archetype 4
  (`sp_return` $`\approx 21.5^\circ\text{C}`$, preceded by a ramp in
  `rh_return`).

To identify the engineered features separating these four novel fault
modes—particularly Novel Archetypes 3 and 4—we run
[`ablate_features()`](https://joelrmath.github.io/isoRouting/reference/ablate_features.md)
on `engine_novel`.

Run LOCO Ablation on Novel Medoids

``` r

novel_ablation_results <- ablate_features(engine_novel)
```

Plot Code

``` r

fig_novel_ablation <- plot_ablation_importance(
  novel_ablation_results,
  top_n         = 5,
  plot_title    = "Novel Sub-Cluster Interpretation via Feature Ablation",
  plot_subtitle = "Decrease in anomaly score when feature is reverted to its baseline median"
)

print(fig_novel_ablation)
```

![](isoRouting_files/figure-html/fig-novel-ablation-1.png)

Figure 32: Top 5 engineered features driving the anomaly score for each
novel sub-cluster medoid, ranked by LOCO ablation.

The LOCO ablation results ([Figure 32](#fig-novel-ablation)) clarify the
feature drivers behind each novel sub-cluster:

- **Novel Cluster 1:** Driven by rapid changes in return temperature
  (`d_t_return_15m`) and humidity (`d_humidity_delta_15m`) coupled with
  power and energy (`dw_power`, `dw_energy`). Whereas Baseline Archetype
  1 was an unpowered moisture disturbance, this fault pairs a moisture
  and return-air transient with a brief power pulse.
- **Novel Cluster 2:** Contains no power or energy features among its
  top five drivers. Unlike Baseline Archetype 3—which was driven by
  15-minute thermal step changes—Novel Cluster 2 is dominated by
  cumulative multi-step displacements (`displacement_supply_margin`,
  `t_sup_displacement`, `displacement_humidity_delta`), capturing the
  sustained thermal ramp and saturation instability.
- **Novel Cluster 3 vs. Novel Cluster 4:** Although both are led by
  `dw_power` (and include `dw_energy`), their secondary drivers explain
  why DIANA separates them:
  - **Novel Cluster 3** is driven by **return-saturation margins**:
    ranks 2, 3, and 4 consist of `d_return_margin_15m`,
    `displacement_return_margin`, and `return_margin`, reflecting the
    $`5^\circ\text{C}`$ drop in `t_saturation` relative to `t_return` at
    startup.
  - **Novel Cluster 4** is driven by **humidity-delta kinematics**
    (`d_humidity_delta_15m` at rank 2 and `run_length_humidity_delta` at
    rank 5) alongside `d_return_margin_15m` (rank 3), capturing the
    two-hour climb in `rh_return` ($`18\% \to 27\%`$) relative to
    `rh_supply` prior to the power surge.

Combining the trajectory profiles
([Figure 31](#fig-novel-medoids-trajectories)) with the LOCO feature
rankings ([Figure 32](#fig-novel-ablation)) suggests the following
physical interpretations for the four novel fault modes:

- **Novel Cluster 1 (Economizer or Outdoor-Air Damper Transient):** A
  one-hour `power` pulse occurs alongside a drop in `t_supply`
  ($`30^\circ\text{C} \to 24^\circ\text{C}`$) and a rise in `t_return`
  ($`18^\circ\text{C} \to 21^\circ\text{C}`$). This pattern might
  represent an economizer or outdoor-air damper opening in response to
  rising indoor return temperatures (`d_t_return_15m`), drawing in
  cooler, more humid autumn air (`d_humidity_delta_15m`) while the
  supply fan powers up to flush the zone.
- **Novel Cluster 2 (Sustained Heating Valve Leak):** Whereas Baseline
  Archetype 3 captured brief unpowered thermal spikes, Novel Cluster 2
  could reflect a heating coil valve stuck partially open over multiple
  hours. In this scenario, hot water continues to heat the supply air
  (`t_sup_displacement`, `displacement_supply_margin`) while electrical
  `power` remains off, triggering downstream oscillations in
  `t_saturation`.
- **Novel Cluster 3 (Mechanical Cooling or Defrost Engagement):** A
  sharp `power` step-up is paired with an immediate drop in both
  `t_supply` and `t_saturation`
  ($`19^\circ\text{C} \to 14^\circ\text{C}`$) at a lower return setpoint
  (`sp_return` $`\approx 19.5^\circ\text{C}`$). Rather than a winter
  heating startup (Baseline Archetype 2), this could reflect
  compressor-driven cooling or a heat-pump defrost cycle that rapidly
  chills the coil below the return-air temperature
  (`d_return_margin_15m`, `displacement_return_margin`).
- **Novel Cluster 4 (Latent Occupancy Load / Dehumidification
  Startup):** Preceded by a steady two-hour climb in `rh_return`
  ($`18\% \to 27\%`$) at a higher setpoint (`sp_return`
  $`\approx 21.5^\circ\text{C}`$), the unit powers on (`dw_power`),
  likely to address accumulated indoor moisture (`d_humidity_delta_15m`,
  `run_length_humidity_delta`), producing a milder drop in `t_supply`
  and `t_saturation` as moisture condenses across the coil.

## 7 Turin HVAC Case Study: Key Findings

Applying the `isoRouting` pipeline to the Turin HVAC telemetry dataset
demonstrated how an unsupervised Isolation Forest can be turned into an
interpretable, end-to-end fault routing system. Across the pre-gap
baseline and post-gap streaming periods, the analysis yielded four main
findings:

- **Feature Dilution vs. Signal Drivers:** Adding 6 mode-dwell counters
  to the 24 thermodynamic and control features compressed the upper tail
  of the anomaly score distribution rather than sharpening it
  ([Figure 12](#fig-score-compression-24-vs-30),
  [Figure 13](#fig-mc-feature-subset-control)). A subsequent
  leave-one-out audit confirmed that 20 of the 24 retained features
  actively drive high anomaly scores
  ([Figure 21](#fig-feature-ranking)). Because forest scoring is fast
  and `DiagnosticEngine` decouples feature selection into external YAML
  files, auditing and swapping feature sets required no changes to the
  downstream pipeline.
- **Validated Multimodal Fault Regimes:** On the pre-gap baseline
  telemetry, varying candidate anomaly thresholds revealed a clear
  operating regime where extracted anomalies separated into $`k = 4`$
  distinct, low-dimensional clusters.
  [`evaluate_k_stability()`](https://joelrmath.github.io/isoRouting/reference/evaluate_k_stability.md)
  ([Figure 23](#fig-engineered-evaluate-stability)) alongside the Monte
  Carlo null controls in
  [`simulate_dip_control()`](https://joelrmath.github.io/isoRouting/reference/simulate_dip_control.md)
  ([Figure 24](#fig-engineered-control-dip)) and
  [`simulate_lid_control()`](https://joelrmath.github.io/isoRouting/reference/simulate_lid_control.md)
  ([Figure 25](#fig-engineered-control-lid)) provided quantitative
  bounds to select both the score cutoff and the number of baseline
  clusters ($`k`$).
- **Interpretable Physical Archetypes:** Partitioning the baseline tail
  by leaf-sharing Hamming distance summarized thousands of timestamps
  into a compact set of concrete historical trajectories
  ([`extract_medoids()`](https://joelrmath.github.io/isoRouting/reference/extract_medoids.md),
  [Figure 26](#fig-engineered-comprehensive-medoids)) logged via
  [`commit_ledger()`](https://joelrmath.github.io/isoRouting/reference/commit_ledger.md).
  Leave-One-Covariate-Out ablation
  ([`ablate_features()`](https://joelrmath.github.io/isoRouting/reference/ablate_features.md),
  [Figure 27](#fig-ablation-results)) linked each archetype directly to
  its driving physical channels—such as supply/return temperature
  displacements and control margins—turning abstract anomaly scores into
  actionable root-cause profiles.
- **Precursor Tracking and Emerging Post-Gap Faults:** Caching the
  baseline medoid signatures (`@baseline_signatures`) and cluster radii
  (`@cluster_radii`) enabled immediate classification of additional
  telemetry without retraining the forest.
  [`route_time_course()`](https://joelrmath.github.io/isoRouting/reference/route_time_course.md)
  revealed sub-threshold precursors leading into major events
  ([Figure 30](#fig-routed-timeline)), while
  [`predict_stream()`](https://joelrmath.github.io/isoRouting/reference/predict_stream.md)
  triaged post-gap telemetry into normal operation, recurring baseline
  archetypes, and out-of-distribution events
  ([Table 6](#tbl-predict-stream)). Branching a secondary engine onto
  the rejected events via
  [`isolate_novel_anomalies()`](https://joelrmath.github.io/isoRouting/reference/isolate_novel_anomalies.md)
  showed that the post-gap novelties were four new emerging fault
  regimes ([Table 7](#tbl-novel-subclusters),
  [Figure 31](#fig-novel-medoids-trajectories),
  [Figure 32](#fig-novel-ablation)).

## References

Amsaleg, Laurent, Oussama Chelly, Teddy Furon, et al. 2015. “Estimating
Local Intrinsic Dimensionality.” *Proceedings of the 21th ACM SIGKDD
International Conference on Knowledge Discovery and Data Mining*, 29–38.
<https://doi.org/10.1145/2783258.2783405>.

Blázquez-Garcı́a, Ane, Angel Conde, Usue Mori, and Jose A Lozano. 2021.
“A Review on Outlier/Anomaly Detection in Time Series Data.” *ACM
Computing Surveys (CSUR)* 54 (3): 1–33.

Borda, Davide. 2022. *Development of Anomaly Detectors for HVAC Systems
Using Machine Learning*. Mendeley Data, V1.
<https://doi.org/10.17632/mjhr46dkj6.1>.

Cook, Andrew A, Gäbor Mı́saroš, and John Murphy. 2019. “Anomaly Detection
for IoT Time-Series Data: A Survey.” *IEEE Internet of Things Journal* 7
(7): 6481–94.

Hartigan, John A., and Pamela M. Hartigan. 1985. “The Dip Test of
Unimodality.” *The Annals of Statistics* 13 (1): 70–84.
<https://doi.org/10.1214/aos/1176346577>.

Houle, Michael E. 2017. “Local Intrinsic Dimensionality, I: An
Extreme-Value-Theoretic Foundation for Similarity Applications.”
*Similarity Search and Applications (SISAP 2017), Lecture Notes in
Computer Science* 10609: 64–79.
<https://doi.org/10.1007/978-3-319-68474-1_5>.

Kaufman, Leonard, and Peter J. Rousseeuw. 1990. *Finding Groups in Data:
An Introduction to Cluster Analysis*. John Wiley & Sons.
<https://doi.org/10.1002/9780470316801>.

Liu, Fei Tony, Kai Ming Ting, and Zhi-Hua Zhou. 2008. “Isolation
Forest.” *2008 Eighth IEEE International Conference on Data Mining*,
413–22. <https://doi.org/10.1109/ICDM.2008.17>.

Phipson, Belinda, and Gordon K. Smyth. 2010. “Permutation p-Values
Should Never Be Zero: Calculating Exact p-Values When Permutations Are
Randomly Drawn.” *Statistical Applications in Genetics and Molecular
Biology* 9 (1): Article 39. <https://doi.org/10.2202/1544-6115.1585>.

Rousseeuw, Peter J. 1987. “Silhouettes: A Graphical Aid to the
Interpretation and Validation of Cluster Analysis.” *Journal of
Computational and Applied Mathematics* 20: 53–65.
<https://doi.org/10.1016/0377-0427(87)90125-7>.

Shokoohi-Yekta, Mohammad, Bing Hu, Hongxia Jin, Jun Wang, and Eamonn
Keogh. 2017. “Generalizing DTW to the Multi-Dimensional Case Requires an
Adaptive Approach.” *Data Mining and Knowledge Discovery* 31 (1): 1–31.
<https://doi.org/10.1007/s10618-016-0455-0>.
