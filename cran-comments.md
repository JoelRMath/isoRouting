## Resubmission

This is a resubmission addressing the feedback from initial CRAN review (Leonie Gamer):

- Formatted literature references in `DESCRIPTION` using the required
  `authors (year) <doi:...>` syntax.
- Added `\value` documentation (describing output class, structure, and meaning)
  to all flagged exported methods (`explore_thresholds`, `extract_medoids`,
  `get_features`, `get_hyperparameters`, `get_ledger`, `get_medoids`,
  `get_scored_time_course`, and `get_time_course`).
- Removed hardcoded `set.seed()` calls from function bodies in
  `R/diagnostic_helpers.R` and `R/DiagnosticEngine.R`, and updated
  `assess_forest_stability(seed = NULL)` to pass optional seeds directly to
  `isotree::isolation.forest(seed = ...)` without modifying R's global RNG
  state.
- Updated `LICENSE` to contain strictly the two required MIT template lines
  (`YEAR` and `COPYRIGHT HOLDER`).

## R CMD check results

0 errors | 0 warnings | 1 note

- This is a new release.

## Test environments

- local macOS (Apple Silicon), R 4.6.0 (0 errors | 0 warnings | 0 notes; 82s)
- win-builder (devel, R Under development (unstable) 2026-12-16 r91107 ucrt): 0 errors | 0 warnings | 1 note (New submission); 323s

## Downstream dependencies

There are currently no downstream dependencies for this package.