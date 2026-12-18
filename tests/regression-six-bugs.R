# Base R tests against the installed DIETCOST package. No testthat required.
library(DIETCOST)

equal_num <- function(actual, expected, tol = 1e-8) {
  stopifnot(isTRUE(all.equal(as.numeric(actual), as.numeric(expected),
                            tolerance = tol)))
}
nutrient_cols <- c("energy_kj_g", "fat_g", "sat_fat_g", "CHO_g",
                   "sugars_g", "fibre_g", "protein_g", "sodium_mg")
emission_cols <- c("CF_gCO2eq", "WF_l", "EF_g_m2")

fixtures <- function(fixed = FALSE) {
  foods <- data.frame(
    food_id = c(1, 2), food_name = c("Food A", "Food B"),
    food_group_id = c(1, 2), food_group = c("Fruit", "Grains"),
    variety = c(1, 1), redmeat = c(FALSE, FALSE),
    serve_size_H = c(100, 100), woman_min_H = c(100, 200),
    woman_max_H = if (fixed) c(100, 200) else c(250, 350),
    CF_gCO2eq = c(100, 200), WF_l = c(10, 20), EF_g_m2 = c(2, 4),
    energy_kj_g = c(400, 800), fat_g = c(1, 2),
    sat_fat_g = c(.2, .4), CHO_g = c(20, 40), sugars_g = c(1, 2),
    fibre_g = c(2, 4), protein_g = c(5, 10), sodium_mg = c(10, 20),
    price = c(2, 3)
  )
  targets <- data.frame(individual = "woman", diet = "H",
                        energy_kj_min = 1, energy_kj_max = 1e6,
                        alcohol_perc_min = 0, alcohol_perc_max = 0,
                        discretionary_perc_min = 0, discretionary_perc_max = 0,
                        takeaway_perc_min = 0, takeaway_perc_max = 0)
  groups <- data.frame(food_group_id = c(1, 2), food_group = c("Fruit", "Grains"),
                       woman_min_serve_H = 0, woman_max_serve_H = 100)
  list(foods = foods, targets = targets, groups = groups)
}
run <- function(f, iterations = 12L, ...) {
  dir <- tempfile("dietcost-regression-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  set.seed(2026)
  out <- DIETCOST::monteCarlo(
    dir_path = dir, iterations = iterations,
    foods_df = f$foods, nutrient_targets_df = f$targets,
    food_group_targets_df = f$groups, person = "woman", diet = "H",
    allowed_varieties = c(1, 2, 3), min_serve_size_difference = .5,
    allow_discretionary = FALSE, allow_alcohol = FALSE, allow_takeaway = FALSE,
    emission_cols = emission_cols, nutrient_cols = nutrient_cols, ...
  )
  csvs <- list.files(out$path_file, pattern = "^meal_plan_.*[.]csv$",
                     full.names = TRUE)
  out$exported <- lapply(csvs, read.csv)
  stopifnot(out$meals_created == length(csvs))
  out
}
check_meal <- function(meal, food) {
  idx <- match(meal$food_id, food$food_id)
  stopifnot(!anyNA(idx))
  equal_num(meal$serves, meal$intake / meal$serve_size)
  for (col in nutrient_cols)
    equal_num(meal[[col]], food[[col]][idx] * meal$intake / 100)
  for (col in emission_cols)
    equal_num(meal[[col]], food[[col]][idx] * meal$intake / 1000)
  equal_num(meal$price, food$price[idx] * meal$intake / 100)
}

# 1 and 2: Multiple hits in the same search, variable intake, no stale serves,
# no repeated conversion of nutrients/price/emissions.
f <- fixtures()
out <- run(f, iterations = 24L)
stopifnot(out$meals_created >= 2)
for (meal in c(out$exported, list(out$last_meal))) check_meal(meal, f$foods)
# Fixed plan: only one unique solution despite repeated hit checks.
f <- fixtures(fixed = TRUE)
out <- run(f, iterations = 4L)
stopifnot(out$meals_created == 1)
check_meal(out$last_meal, f$foods)
cat("PASS: serves and repeated exports\n")

# 3: Energy contribution of three groups with different intakes.
groups_meal <- data.frame(food_group = c("Alcohol", "Discretionary foods", "Takeaway", "Fruit"),
                          food_group_id = 1:4, energy_kj_g = c(200, 400, 100, 500),
                          intake = c(150, 50, 250, 100))
tot <- sum(groups_meal$energy_kj_g * groups_meal$intake / 100)
perc <- DIETCOST::getPerc(data.frame(nutrient = "energy", value = tot), groups_meal)
for (i in 1:3) {
  key <- c("alcohol_perc", "discretionary_perc", "takeaway_perc")[i]
  equal_num(perc$value[perc$nutrient == key],
            groups_meal$energy_kj_g[i] * groups_meal$intake[i] / tot)
}
absent <- DIETCOST::getPerc(data.frame(nutrient = "energy", value = 500),
                           groups_meal[4, , drop = FALSE])
equal_num(absent$value[match(c("alcohol_perc", "discretionary_perc",
                               "takeaway_perc"), absent$nutrient)], c(0, 0, 0))
cat("PASS: energy percentages\n")

# 4: A group absent from the eligible foods has zero servings, so a
# positive minimum prevents all hits (and is visible in the diagnostics).
f <- fixtures(fixed = TRUE)
f$groups <- rbind(f$groups, data.frame(food_group_id = 3,
                 food_group = "Legumes", woman_min_serve_H = 1,
                 woman_max_serve_H = 100))
out <- run(f, iterations = 3L)
stopifnot(out$meals_created == 0)
equal_num(out$serves_diff$value[out$serves_diff$food_group_id == 3], -7)
cat("PASS: absent group\n")

# 5: No links, one link, two links, violation with missing high-side food.
f <- fixtures(fixed = TRUE)
out <- run(f, iterations = 3L, linked_low_1 = 1, linked_high_1 = 2)
stopifnot(out$meals_created == 1, identical(out$iterations_lk$link, "pair_1"))
out <- run(f, iterations = 3L, linked_low_1 = 1, linked_high_1 = 2,
           linked_low_2 = 2, linked_high_2 = 2)
stopifnot(out$meals_created == 1,
          identical(out$iterations_lk$link, c("pair_1", "pair_2")))
out <- run(f, iterations = 3L, linked_low_1 = 1, linked_high_1 = 999)
stopifnot(out$meals_created == 0, out$iterations_lk$low == 3,
          out$iterations_lk$high == 0)
out <- run(f, iterations = 3L, linked_low_1 = 1, linked_high_1 = 2,
           linked_low_2 = 2, linked_high_2 = 999)
stopifnot(out$meals_created == 0,
          out$iterations_lk$low[out$iterations_lk$link == "pair_1"] == 0,
          out$iterations_lk$low[out$iterations_lk$link == "pair_2"] == 3)
equal_num(DIETCOST::checkLinkedFoods(data.frame(food_id = c(1, 2),
                         serves = c(1, 2)), low = 1, high = 2), 1)
cat("PASS: links\n")

# 6: Same sole nutrient violation on every iteration.
f <- fixtures(fixed = TRUE)
f$targets$energy_kj_min <- 1e5
out <- run(f, iterations = 4L)
stopifnot(out$meals_created == 0)
equal_num(out$iterations_constraints$low[out$iterations_constraints$nutrient == "energy"], 4)
equal_num(out$iterations_constraints$high[out$iterations_constraints$nutrient == "energy"], 0)
cat("PASS: nutrient counters\n")
