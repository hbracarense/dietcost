# Tests for the weekly factor, absent vs explicit-zero constraints, and fresh search.
library(DIETCOST)

eq <- function(x, y) stopifnot(isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = 1e-8)))
raw <- data.frame(food_id = 1, serve_size = 100, woman_min = 10, woman_max = 20)
weekly <- DIETCOST::treat_df(raw, "min", "max", "_C", 2, NULL)
legacy <- DIETCOST::treat_df(raw, "min", "max", "_C", 2, NULL, period_scale = 2)
eq(weekly$woman_min_C, 10)
eq(weekly$woman_max_C, 40)
eq(legacy$woman_min_C, 20)
eq(legacy$woman_max_C, 80)
cat("PASS: weekly and historical scales\n")

(function() {
  file <- tempfile(fileext = ".xlsx")
  on.exit(unlink(file), add = TRUE)
  groups <- data.frame(
    food_group = c("Fruit", "Grains", "Alcohol", "Discretionary foods", "Starchy vegetables"),
    woman_min_serve = c(NA, 1, NA, 0, 0),
    woman_max_serve = c(2, NA, NA, 0, 0))
  # Takeaway is absent from the worksheet but present among eligible groups.
  xlsx::write.xlsx(groups, file, sheetName = "constraints_C_diet_food_groups",
                   row.names = FALSE, showNA = FALSE)
  all_groups <- data.frame(food_group = c(groups$food_group, "Takeaway"),
                           food_group_id = 1:6)
  fg <- DIETCOST::foodGroupData(file, all_groups, "C")
  stopifnot(all(is.na(fg$woman_min_serve_C[fg$food_group %in% c("Alcohol","Takeaway")])))
  stopifnot(all(is.na(fg$woman_max_serve_C[fg$food_group %in% c("Alcohol","Takeaway")])))
  wk <- DIETCOST::convertWeeklyFoodGroups(fg, "C", "woman")
  stopifnot(setequal(wk$food_group, c("Fruit","Grains","Discretionary foods","Starchy vegetables")))
  eq(wk$max[wk$food_group == "Fruit"], 2)
  eq(wk$min[wk$food_group == "Grains"], 1)
  stopifnot(is.na(wk$min[wk$food_group == "Fruit"]),
            is.na(wk$max[wk$food_group == "Grains"]))
  eq(wk$max[wk$food_group %in% c("Discretionary foods","Starchy vegetables")], c(0,0))
  # Every optional group is tested symmetrically with absent, zero and unilateral limits.
  for (group in c("Alcohol", "Discretionary foods", "Takeaway", "Fruit")) {
    g <- data.frame(food_group = group, food_group_id = 1,
                    woman_min_serve_C = NA_real_, woman_max_serve_C = NA_real_)
    stopifnot(nrow(DIETCOST::convertWeeklyFoodGroups(g,"C","woman")) == 0)
    g$woman_max_serve_C <- 0
    target <- DIETCOST::convertWeeklyFoodGroups(g,"C","woman")
    actual <- data.frame(food_group = group, food_group_id = 1, value = 1)
    eq(DIETCOST::getDifference(target,actual,c("food_group","food_group_id"))$value,1)
    g$woman_max_serve_C <- NA_real_
    g$woman_min_serve_C <- 2/7
    eq(DIETCOST::getDifference(DIETCOST::convertWeeklyFoodGroups(g,"C","woman"),
                               actual,c("food_group","food_group_id"))$value,-1)
  }
  stopifnot(is.null(DIETCOST::checks_optional_food_groups(TRUE,NULL)))
  eq(DIETCOST::checks_optional_food_groups(FALSE,NULL),0)
  stopifnot(is.na(DIETCOST::check_min_exists(data.frame(id=1),TRUE,"min")$min))
  st <- data.frame(food_group="Starchy vegetables",woman_max_serve_C=0)
  eq(DIETCOST::starchy_fill(st,"Starchy vegetables","serve","max")$woman_max_serve_C,0)
  cat("PASS: missing, zero and unilateral group bounds (all optional groups)\n")
  targets <- data.frame(individual="woman", diet="C", energy_mj_min=5,
                        energy_mj_max=10, fat_grams_min=10,
                        protein_grams_min=NA_real_, protein_grams_max=NA_real_,
                        alcohol_perc_min=NA_real_, alcohol_perc_max=NA_real_,
                        discretionary_perc_min=0, discretionary_perc_max=0,
                        takeaway_perc_min=1, takeaway_perc_max=NA_real_)
  xlsx::write.xlsx(targets,file,sheetName="nutrient_targets",append=TRUE,
                   row.names=FALSE,showNA=FALSE)
  nt <- DIETCOST::createNutrientTargets(file)
  nw <- DIETCOST::convertWeeklyNutrientTargets(nt,"C","woman")
  stopifnot(!"alcohol_perc" %in% nw$nutrient, !"protein" %in% nw$nutrient)
  eq(nw$min[nw$nutrient=="energy"],35000)
  eq(nw$max[nw$nutrient=="energy"],70000)
  eq(nw$min[nw$nutrient=="fat"],70)
  stopifnot(is.na(nw$max[nw$nutrient=="fat"]))
  eq(nw$max[nw$nutrient=="discretionary_perc"],0)
  eq(nw$min[nw$nutrient=="takeaway_perc"],1)
  stopifnot(is.na(nw$max[nw$nutrient=="takeaway_perc"]))
  for (group in c("alcohol","discretionary","takeaway")) {
    args <- list(filepath=file)
    args[[paste0("allow_",group)]] <- FALSE
    disabled <- do.call(DIETCOST::createNutrientTargets,args)
    eq(disabled[[paste0(group,"_perc_min")]],0)
    eq(disabled[[paste0(group,"_perc_max")]],0)
    args[[paste0("allow_",group)]] <- TRUE
    args[[paste0(group,"_perc_max")]] <- 10
    overridden <- do.call(DIETCOST::createNutrientTargets,args)
    eq(overridden[[paste0(group,"_perc_max")]],10)
  }
  stopifnot(!DIETCOST::checkZeroDiff(data.frame(value=NA_real_)))
  eq(DIETCOST::diff_calc(5, NA, 3),2)
  eq(DIETCOST::diff_calc(1, 3, NA),-2)
  cat("PASS: nutrient targets, optional energy limits and absent bounds\n")
})()

# Original per-food probability is preserved, but each eligible row gets a draw.
(function() {
  df <- data.frame(id=1:10,g=c(rep(1,8),2,2))
  set.seed(2026)
  keep <- c(which(runif(8)<=0.4),9,10)
  set.seed(2026)
  eq(DIETCOST:::random_plan(df,"g",1)$id,keep)
  cat("PASS: independent optional food selection without skipped rows\n")
})()

# Trace the actual fresh generator in the installed namespace. A fixed diet
# yields one unique hit, a fresh draw for iteration 2 and duplicate detection thereafter.
(function() {
  foods <- data.frame(food_id=c(1,2), food_name=c("Food A","Food B"),
                      food_group_id=c(1,2), food_group=c("Fruit","Grains"),
                      variety=1, redmeat=FALSE, serve_size_C=100,
                      woman_min_C=c(100,200), woman_max_C=c(100,200),
                      CF_gCO2eq=100, WF_l=10, EF_g_m2=2,
                      energy_kj_g=c(400,800), fat_g=1, sat_fat_g=.2,
                      CHO_g=20, sugars_g=1, fibre_g=2, protein_g=5,
                      sodium_mg=10, price=2)
  # No explicit optional-group percentages: they must not create errors or zeros.
  nt <- data.frame(individual="woman", diet="C", energy_kj_min=1, energy_kj_max=1e6)
  fg <- data.frame(food_group_id=c(1,2), food_group=c("Fruit","Grains"),
                   woman_min_serve_C=0,woman_max_serve_C=100)
  dir <- tempfile("dietcost-restart-")
  dir.create(dir)
  counter <- ".dietcost_test_fresh_draws"
  assign(counter,0L,envir=.GlobalEnv)
  on.exit({unlink(dir,recursive=TRUE);rm(list=counter,envir=.GlobalEnv)}, add=TRUE)
  invisible(trace("createRandomMeal", tracer=quote({
    assign(".dietcost_test_fresh_draws",
           get(".dietcost_test_fresh_draws",envir=.GlobalEnv)+1L,envir=.GlobalEnv)
  }), where=asNamespace("DIETCOST"),print=FALSE))
  on.exit(untrace("createRandomMeal",where=asNamespace("DIETCOST")),add=TRUE)
  out <- DIETCOST::monteCarlo(dir,4L,foods,nt,fg,"woman","C",1,.1,
                             allow_alcohol=TRUE,allow_discretionary=TRUE,allow_takeaway=TRUE)
  stopifnot(out$meals_created == 1L,
            get(counter,envir=.GlobalEnv)==2L,
            length(list.files(out$path_file,pattern="^meal_plan_"))==1L)
  cat("PASS: random restart after unique hit and duplicate rejection\n")
})()
