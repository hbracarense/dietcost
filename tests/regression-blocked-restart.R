# Real fresh draws: construct a deterministic seed whose first optional food
# is excluded and second is retained. The other food and all amounts are fixed.
library(DIETCOST)
(function() {
  seed <- which(vapply(seq_len(1000), function(s) {
    set.seed(s)
    draws <- runif(2)
    draws[1] > .4 && draws[2] <= .4
  }, logical(1)))[1]
  stopifnot(!is.na(seed))
  eq <- function(x,y) stopifnot(isTRUE(all.equal(as.numeric(x),as.numeric(y),tolerance=1e-8)))
  foods <- function(group) data.frame(
    food_id=c(1,2), food_name=c("Fixed food","Optional food"),
    food_group_id=c(1,2), food_group=c("Fruit",group),
    variety=1, redmeat=FALSE, serve_size_C=100,
    woman_min_C=100, woman_max_C=100,
    CF_gCO2eq=100, WF_l=10, EF_g_m2=2,
    energy_kj_g=400, fat_g=1, sat_fat_g=.2,
    CHO_g=20, sugars_g=1, fibre_g=2, protein_g=5, sodium_mg=10, price=2)
  targets <- function() data.frame(individual="woman",diet="C",energy_kj_min=1,energy_kj_max=1e6)
  groups <- function(group) data.frame(
    food_group_id=c(1,2), food_group=c("Fruit",group),
    woman_min_serve_C=c(0,NA), woman_max_serve_C=c(100,NA))
  run <- function(f,nt,fg,iterations=2L, ..., report=FALSE) {
    dir <- tempfile("dietcost-blocked-")
    dir.create(dir)
    on.exit(unlink(dir,recursive=TRUE),add=TRUE)
    set.seed(seed)
    out <- DIETCOST::monteCarlo(dir,iterations,f,nt,fg,"woman","C",1,.1,
      allow_alcohol=TRUE,allow_discretionary=TRUE,allow_takeaway=TRUE,...)
    csvs <- list.files(out$path_file,pattern="^meal_plan_[0-9]+[.]csv$",full.names=TRUE)
    stopifnot(length(csvs)==out$meals_created)
    out$exported <- lapply(csvs,read.csv)
    if (report) {
      DIETCOST::printResults(dir,out,"woman","C",1,iterations)
      xlsx_path <- list.files(dir,pattern="^results_.*[.]xlsx$",full.names=TRUE)
      stopifnot(length(xlsx_path)==1L,"Restarts" %in% readxl::excel_sheets(xlsx_path))
      out$excel_restarts <- readxl::read_excel(xlsx_path,sheet="Restarts")
    }
    out
  }
  check_restart <- function(out,reason,blocked,drawn) {
    diag <- out$restart_diagnostics
    eq(diag$blocked_iterations[diag$reason==reason],blocked)
    eq(diag$restarts[diag$reason==reason],drawn)
    stopifnot(all(diag$restarts<=diag$blocked_iterations))
  }
  labels <- c(alcohol="Alcohol",discretionary="Discretionary foods",takeaway="Takeaway")
  for (kind in names(labels)) {
    label <- labels[[kind]]
    f <- foods(label); nt <- targets(); fg <- groups(label)
    nt[[paste0(kind,"_perc_min")]] <- 1
    nt[[paste0(kind,"_perc_max")]] <- 100
    out <- run(f,nt,fg,report=(kind=="alcohol"))
    stopifnot(out$meals_created==1L,2 %in% out$exported[[1]]$food_id)
    check_restart(out,"nutrient_no_food",1,1)
    if (kind=="alcohol") {
      eq(out$excel_restarts$blocked_iterations,out$restart_diagnostics$blocked_iterations)
      eq(out$excel_restarts$restarts,out$restart_diagnostics$restarts)
    }
    # The same regeneration applies to absolute food-group minima.
    fg$woman_min_serve_C[2] <- 1/7
    out <- run(f,targets(),fg)
    stopifnot(out$meals_created==1L,2 %in% out$exported[[1]]$food_id)
    check_restart(out,"food_group_no_food",1,1)
  }
  cat("PASS: restart on absent required optional nutrients/groups (all three groups)\n")

  # First draw lacks the higher-side food. The lower-side food is at its
  # minimum, so no link adjustment is possible. Fresh draw restores the pair.
  f <- foods("Alcohol"); nt <- targets(); fg <- groups("Alcohol")
  out <- run(f,nt,fg,linked_low_1=1,linked_high_1=2)
  stopifnot(out$meals_created==1L,2 %in% out$exported[[1]]$food_id)
  check_restart(out,"linked_no_adjustment",1,1)
  eq(out$iterations_lk$low,1)
  cat("PASS: restart when neither direction can correct a food link\n")

  # There is no eligible food for the missing group anywhere in the database.
  # Never declare a hit, and never draw beyond the configured budget.
  f <- foods("Alcohol")[1,,drop=FALSE]; fg <- groups("Alcohol")
  fg$woman_min_serve_C[2] <- 1/7
  out <- run(f,targets(),fg,iterations=3L)
  stopifnot(out$meals_created==0L)
  check_restart(out,"food_group_no_food",3,2)
  eq(out$serves_diff$value[out$serves_diff$food_group_id==2],-1)
  cat("PASS: globally infeasible candidate retains constraints and iteration budget\n")

  # Workbook targets are retained unless an override is explicitly requested.
  file <- tempfile(fileext=".xlsx")
  on.exit(unlink(file),add=TRUE)
  original <- data.frame(individual="woman",diet="C",
    energy_mj_min=5,energy_mj_max=10,
    alcohol_perc_min=.2,alcohol_perc_max=.4,
    discretionary_perc_min=4.2,discretionary_perc_max=12.7,
    takeaway_perc_min=0,takeaway_perc_max=0)
  xlsx::write.xlsx(original,file,sheetName="nutrient_targets",row.names=FALSE)
  nt <- DIETCOST::createNutrientTargets(file,allow_takeaway=FALSE)
  eq(nt$alcohol_perc_min,.2);eq(nt$alcohol_perc_max,.4)
  eq(nt$discretionary_perc_min,4.2);eq(nt$discretionary_perc_max,12.7)
  eq(nt$takeaway_perc_max,0)
  override <- DIETCOST::createNutrientTargets(file,alcohol_perc_max=20,discretionary_perc_max=100)
  eq(override$alcohol_perc_max,20);eq(override$discretionary_perc_max,100)
  cat("PASS: original workbook maxima and explicit sensitivity overrides\n")
})()
