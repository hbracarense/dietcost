# Internal helpers for post-processing. Do not change the search algorithm.
savedMealFiles <- function(path_file) {
  if (!dir.exists(path_file)) stop('Meal directory does not exist: ', path_file)
  pattern <- '^meal_plan_[0-9]+[.]csv$'
  direct <- list.files(path_file, pattern = pattern, full.names = TRUE)
  direct <- direct[!dir.exists(direct)]
  if (length(direct)) return(sort(direct))
  # Accept the simulation parent if it contains exactly one run with CSVs.
  # Never combine separate runs by accident.
  dirs <- list.dirs(path_file, full.names = TRUE, recursive = FALSE)
  dirs <- dirs[grepl('^results_', basename(dirs))]
  hits <- lapply(dirs, function(d) {
    files <- list.files(d, pattern = pattern, full.names = TRUE)
    files[!dir.exists(files)]
  })
  hits <- hits[lengths(hits) > 0L]
  if (length(hits) > 1L)
    stop('Multiple runs contain meal CSVs. Select the exact results_ folder.')
  if (!length(hits))
    stop("There aren't any meal_plan_*.csv files in the specified run.")
  sort(hits[[1]])
}

savedMealRead <- function(file, numeric_cols) {
  meal <- read.csv(file, stringsAsFactors = FALSE, check.names = FALSE)
  required <- c('food_group', numeric_cols)
  missing <- setdiff(required, names(meal))
  if (length(missing))
    stop('Missing columns in ', basename(file), ': ', paste(missing, collapse = ', '))
  if (anyDuplicated(names(meal)) || !nrow(meal))
    stop('Empty meal or duplicate column names: ', basename(file))
  if (anyNA(meal$food_group) || any(!nzchar(trimws(meal$food_group))))
    stop('Missing food group in ', basename(file))
  meal$food_group <- sauces_protein_discretionary_change(trimws(meal$food_group))
  meal$food_group[tolower(meal$food_group) == 'ssb'] <- 'ssb'
  for (col in numeric_cols) {
    if (!is.numeric(meal[[col]]) || any(!is.finite(meal[[col]])))
      stop('Invalid/missing numeric values in ', basename(file), ': ', col)
  }
  meal
}

# Preserve historical item names; use canonical group names for matching.
savedMealGroupKeys <- function() {
  c(fruit = 'Fruit', vegetable = 'Vegetables', grains = 'Grains',
    dairy = 'Dairy/alternatives', protein = 'Protein', fats = 'Fats & oils',
    sauces = 'Sauces', beverages = 'Beverages', ssb = 'ssb',
    starchy = 'Starchy vegetables', red_meat = 'red meat', alcohol = 'Alcohol',
    discretionary = 'Discretionary foods', takeaway = 'Takeaway',
    legumes = 'Legumes')
}

savedMealStatistics <- function(values, confidence_interval, label = 'item') {
  # The first meal contains all standard metrics; custom metrics are appended
  # when first observed. Their absence from another meal means zero.
  keys <- unique(unlist(lapply(values, names), use.names = FALSE))
  n <- length(values)
  m <- matrix(0, nrow = length(keys), ncol = n, dimnames = list(keys, NULL))
  for (i in seq_along(values)) m[names(values[[i]]), i] <- values[[i]]
  avg <- rowMeans(m)
  margin <- rep(NA_real_, length(keys))
  if (n > 1L) {
    s <- apply(m, 1, sd)
    critical <- if (n <= 30L) qt(1 - confidence_interval/2, df = n - 1L) else
      qnorm(1 - confidence_interval/2)
    margin <- critical * s / sqrt(n)
  }
  out <- data.frame(key = c(keys, 'n'), value = c(avg, n),
                    margin = c(margin, NA_real_), stringsAsFactors = FALSE)
  names(out)[1] <- label
  out
}

savedMealMetrics <- function(meal) {
  sums <- function(col) sum(meal[[col]])
  energy <- sums('energy_kj_g')
  if (!is.finite(energy) || energy <= 0)
    stop('A saved meal must have positive total energy for percentage reports.')
  # Red meat in the solver is classified by flag, not by group alone.
  # Legacy files without the flag retain the old group-based behaviour.
  redmeat <- meal$food_group == 'red meat'
  if ('redmeat' %in% names(meal)) {
    flag <- as.logical(meal$redmeat)
    if (anyNA(flag)) stop('Invalid redmeat flag in saved meal.')
    redmeat <- flag
  }
  # Same order, metric names and conversion factors as the original report.
  base <- c(energy_kj_g = energy, fat_g = sums('fat_g'),
            sat_fat_g = sums('sat_fat_g'), CHO_g = sums('CHO_g'),
            sugars_g = sums('sugars_g'), protein_g = sums('protein_g'),
            fat_perc = sums('fat_g') * 37.7 / energy * 100,
            sat_fat_perc = sums('sat_fat_g') * 37.7 / energy * 100,
            CHO_perc = sums('CHO_g') * 16.7 / energy * 100,
            sugars_perc = sums('sugars_g') * 16.7 / energy * 100,
            fibre_g = sums('fibre_g'),
            protein_perc = sums('protein_g') * 16.7 / energy * 100,
            red_meat_g = sum(meal$intake[redmeat]),
            sodium_mg = sums('sodium_mg'))
  groups <- savedMealGroupKeys()
  serves <- vapply(groups, function(g) sum(meal$serves[meal$food_group == g]), numeric(1))
  names(serves) <- paste0(names(groups), '_serves')
  # Preserve the original protein_foods_perc metric name (protein_serves remains).
  perc <- vapply(groups, function(g) sum(meal$energy_kj_g[meal$food_group == g]) / energy * 100, numeric(1))
  names(perc) <- paste0(names(groups), '_perc')
  names(perc)[names(perc) == 'protein_perc'] <- 'protein_foods_perc'
  financial <- vapply(c('price', 'CF_gCO2eq', 'WF_l', 'EF_g_m2'), sums, numeric(1))
  # Legacy 46 metrics first; independent Legumes and other custom groups appended.
  result <- c(base, serves[seq_len(14)], perc[seq_len(14)], financial,
              serves['legumes_serves'], perc['legumes_perc'])
  extra <- sort(setdiff(unique(meal$food_group), unname(groups)))
  for (g in extra) {
    result[paste0('group:', g, ':serves')] <- sum(meal$serves[meal$food_group == g])
    result[paste0('group:', g, ':perc')] <- sum(meal$energy_kj_g[meal$food_group == g]) / energy * 100
  }
  result
}

savedMealGroupedMetrics <- function(meal, col) {
  groups <- unique(c(unname(savedMealGroupKeys()), sort(unique(meal$food_group))))
  vapply(stats::setNames(groups, groups),
         function(g) sum(meal[[col]][meal$food_group == g]), numeric(1))
}
