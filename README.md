# DIETCOST

DIETCOST provides tools for Monte Carlo simulation of diets under user-defined
nutrient, food group and food intake constraints. It supports the estimation
of dietary costs and carbon, water and ecological footprints, together with
data preparation and statistical summaries of simulated diets.

The package is an R implementation of the DIETCOST approach described by
Vandevijvere, Young, Mackay, Swinburn and Gahegan (2018)
([doi:10.1186/s12966-018-0648-6](https://doi.org/10.1186/s12966-018-0648-6)).

## Installation

Install the published version from CRAN:

```r
install.packages("DIETCOST")
```

Alternatively, install from GitHub:

```r
# install.packages("remotes")
remotes::install_github("hbracarense/dietcost")
```

## Quick start

The following example uses the standard workbook included with DIETCOST
and the interface available in version 1.0.0.1.

### 1. Prepare the input data

```r
library(DIETCOST)

filepath <- system.file("extdata", "dataset.xlsx", package = "DIETCOST")

redmeat_ids <- c(
  71003, 71008, 71041, 81005, 81021, 81022, 81026, 81027, 81029
)

foods_df <- foodData(
  filepath = filepath,
  redmeat_ids = redmeat_ids,
  diets = "C",
  max_scale = 2,
  period_scale = 1
)

food_groups_df <- foodGroupData(
  filepath = filepath,
  df_foods = foods_df,
  diets = "C"
)

nutrient_targets <- createNutrientTargets(
  filepath = filepath,
  allow_takeaway = FALSE
)
```

The workbook can be copied and customized for other populations, dietary
patterns, food compositions, prices and environmental indicators. Nutrient
composition and prices are supplied per 100 g of food, and environmental
indicators per kg. Food IDs must identify the same foods across input tables.

### 2. Run a simulation

```r
output_dir <- tempfile("dietcost_", tmpdir = tempdir())
dir.create(output_dir)
set.seed(2026)

monteCarloSimulation(
  dir_path = output_dir,
  iterations = 1000,
  foods_df = foods_df,
  nutrient_targets_df = nutrient_targets,
  food_group_targets_df = food_groups_df,
  person = "woman",
  diet = "C",
  allowed_varieties = c(1, 2, 3),
  min_serve_size_difference = 0.5,
  allow_discretionary = TRUE,
  allow_alcohol = TRUE,
  allow_takeaway = FALSE
)
```

The simulation writes an Excel report containing the applied constraints,
iteration diagnostics and restart counts. Each unique feasible diet is
saved as a CSV file in a timestamped results directory. The number of
feasible diets depends on the inputs, search parameters and random seed;
a finite run may return no feasible diets even when solutions exist.

### 3. Summarize feasible diets

```r
run_dir <- list.dirs(output_dir, recursive = FALSE, full.names = TRUE)
run_dir <- run_dir[grepl("^results_", basename(run_dir))]
stopifnot(length(run_dir) == 1L)

meals <- list.files(run_dir, pattern = "^meal_plan_[0-9]+[.]csv$")

if (length(meals) > 0L) {
  report_dir <- file.path(output_dir, "reports")
  dir.create(report_dir)

  calculateResults(run_dir, report_dir, confidence_interval = 0.05)
  calculateGroupedResults(run_dir, report_dir, confidence_interval = 0.05)
}
```

These functions summarize nutritional composition, costs and environmental
indicators across the saved diets. The reported confidence-interval margins
are descriptive summaries of simulated results; the search does not
guarantee independent or uniformly sampled diets.

## Constraint handling and search

- Simulations use a seven-day target horizon. Weekly individual food
  bounds are used directly with `period_scale = 1` (the default).
  Set `period_scale = 2` to reproduce the historical individual-bound
  multiplier without changing the seven-day horizon.
- `max_scale` scales the upper individual food bounds.
- Missing nutrient and food group bounds are inactive. A specified zero
  remains an active constraint, and one-sided bounds are supported.
- Percentage limits for alcohol, discretionary foods and takeaway are taken
  from the workbook unless explicitly overridden. Disabling an optional
  group imposes zero percentage bounds and excludes that group from selection.
- After each newly saved feasible diet, the search starts from a new
  random candidate. Duplicate diets are not saved.
- Candidates blocked by the absence of an eligible food or by an
  unadjustable linked-food constraint are restarted within the specified
  iteration budget.

See [NEWS.md](NEWS.md) for version history and the R help pages for
function arguments and examples.

## License and support

DIETCOST is distributed under the MIT license. See [LICENSE](LICENSE).

Report issues or request features through the
[issue tracker](https://github.com/hbracarense/dietcost/issues).
