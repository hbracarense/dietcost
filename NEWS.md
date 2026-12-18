# DIETCOST 1.0.0.1

## Simulation and constraint handling

- Recalculate servings whenever food intake changes and export diet data
  without modifying the candidate used by the simulation.
- Correct energy contribution calculations for alcohol, discretionary foods
  and takeaway by weighting food energy by actual intake.
- Enforce defined food group constraints when the group is absent from a
  candidate, using zero servings as its actual contribution.
- Correct linked-food validation, adjustment directions and diagnostic
  counters, as well as the counter for nutrient values below their minimum.
- Identify duplicate diets by their food IDs and intake quantities.
- Introduce `period_scale` for individual food bounds. The default
  (`period_scale = 1`) uses weekly input bounds directly; `period_scale = 2`
  reproduces the historical individual-bound multiplier. The seven-day
  target horizon and `max_scale` upper-bound multiplier are retained.
- Distinguish missing nutrient and food group bounds from explicitly defined
  zero bounds; support one-sided constraints without imposing an implicit
  starchy vegetable limit.
- Preserve workbook percentage limits for alcohol, discretionary foods and
  takeaway unless explicitly overridden. Disabled optional groups receive
  zero percentage bounds.
- Start a new random search after each newly saved feasible diet. Duplicate
  diets are not exported and retain the fallback adjustment procedure.
- Prevent skipped rows during random selection of optional foods while
  retaining the existing selection probability.
- Prevent undefined nutrient measurements from being accepted as feasible.
- Restart candidates when the violated nutrient or food group constraint
  has no eligible food, or when a violated food link cannot be adjusted.
  Restarts respect the iteration budget and do not relax constraints.
- Preserve column names when processing a single minimum or maximum
  constraint column.

## Results and reporting

- Resolve the selected simulation's CSV directory and reject ambiguous
  directories containing multiple runs.
- Normalize food group labels, retain existing report metrics and append
  metrics for legumes and additional food groups.
- Validate required numeric fields, distinguish missing values from absent
  group totals and use red meat flags when available.
- Retain existing Excel report sheets and statistical summary formulas.
- Add a `Restarts` worksheet distinguishing blocked iterations from
  actual restarts.

## Documentation and validation

- Update examples, weekly input guidance and minimum dependency versions.
- Add regression tests for simulation, constraint handling, random restarts,
  duplicate detection and saved-diet reports.
