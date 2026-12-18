# Limit JVM parallelism during regression testing.
options(java.parameters = c(
  getOption("java.parameters"),
  "-XX:+IgnoreUnrecognizedVMOptions",
  "-XX:ActiveProcessorCount=1",
  "-XX:+UseSerialGC"
))

# Tests for saved CSV report inputs, totals and confidence intervals.
library(DIETCOST)
num_equal <- function(x,y) stopifnot(isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = 1e-8)))
root <- tempfile("dietcost-reports-")
dir.create(root)
run <- file.path(root, "results_20261215000000")
dir.create(run)
reports <- file.path(root, "reports")
dir.create(reports)
# One old-style and one new-style CSV; one independent legumes row and a
# custom group present in only one meal.
a <- data.frame(
 food_group = c("Protein foods: Meat, poultry, seafood, eggs, legumes, nuts, seeds",
                "Sauces, dressings, spreads, sugars", "Legumes", "Custom group"),
 redmeat = c(TRUE,FALSE,FALSE,FALSE),
 intake = c(100,50,80,20), serves = c(1,.5,2,.2),
 energy_kj_g = c(400,200,300,100), fat_g = c(10,2,1,1),
 sat_fat_g = c(1,.5,0,0), CHO_g = c(20,15,30,2),
 sugars_g = c(2,3,1,1), protein_g = c(10,2,5,1), fibre_g = c(1,1,3,1),
 sodium_mg = c(20,30,10,2), price = c(4,2,3,1),
 CF_gCO2eq = c(100,20,30,5), WF_l = c(40,20,30,10), EF_g_m2 = c(5,2,3,1))
b <- a[1:3,]
b$food_group <- c("Protein","Sauces","Legumes")
b$price <- c(8,4,6)
b$serves <- c(2,1,4)
write.csv(a, file.path(run, 'meal_plan_1.csv'), row.names = FALSE)
write.csv(b, file.path(run, 'meal_plan_2.csv'), row.names = FALSE)
writeLines("not a diet", file.path(run, 'meal_plan_notes.txt'))
files <- DIETCOST:::savedMealFiles(root)
stopifnot(length(files) == 2L,
          identical(files, DIETCOST:::savedMealFiles(run)))
second <- file.path(root, "results_20261215000001")
dir.create(second)
write.csv(a, file.path(second,'meal_plan_1.csv'), row.names=FALSE)
stopifnot(inherits(try(DIETCOST:::savedMealFiles(root), silent=TRUE),"try-error"))
stopifnot(length(DIETCOST:::savedMealFiles(run)) == 2L)
unlink(second,recursive=TRUE)
cols <- setdiff(names(a), c("food_group", "redmeat"))
meals <- lapply(files, DIETCOST:::savedMealRead, numeric_cols = cols)
stopifnot(identical(meals[[1]]$food_group, c("Protein","Sauces","Legumes","Custom group")))
metrics <- lapply(meals, DIETCOST:::savedMealMetrics)
stats <- DIETCOST:::savedMealStatistics(metrics, .05, 'item')
v <- function(k) stats$value[stats$item == k]
num_equal(v("protein_serves"),1.5)
num_equal(v("sauces_serves"),.75)
num_equal(v("legumes_serves"),3)
num_equal(v("group:Custom group:serves"),.1)
num_equal(v("protein_foods_perc"),mean(c(40,400/900*100)))
num_equal(v("red_meat_g"),100)
num_equal(v("price"),14)
num_equal(v("n"),2)
num_equal(stats$margin[stats$item == 'price'], stats::qt(.975,1)*sd(c(10,18))/sqrt(2))
single <- DIETCOST:::savedMealStatistics(metrics[1],.05,'item')
stopifnot(all(is.na(single$margin)))
for (col in c('price','CF_gCO2eq','WF_l','EF_g_m2')) {
  grouped <- lapply(meals, DIETCOST:::savedMealGroupedMetrics, col=col)
  out <- DIETCOST:::savedMealStatistics(grouped,.05,'group')
  num_equal(sum(out$value[out$group != 'n']),mean(vapply(meals,function(m) sum(m[[col]]),numeric(1))))
  stopifnot(all(c('Protein','Sauces','Legumes','Custom group') %in% out$group))
}
# End-to-end writer/reader smoke test (xlsx/Java required by DIETCOST).
calculateResults(root,reports,.05)
calculateGroupedResults(run,reports,.05)
general <- list.files(reports, '^calculated_results_.*[.]xlsx$', full.names=TRUE)
grouped <- list.files(reports, '^calculated_group_results_.*[.]xlsx$',full.names=TRUE)
stopifnot(length(general)==1L,length(grouped)==1L)
g <- readxl::read_excel(general,sheet='Results')
num_equal(g$value[g$item=='protein_serves'],1.5)
for (sheet in c('Price','CF_gCO2eq','WF_l','EF_g_m2')) {
 out <- readxl::read_excel(grouped,sheet=sheet)
 col <- if(sheet=='Price') 'price' else sheet
 num_equal(sum(out$value[out$group!='n']),mean(vapply(meals,function(m) sum(m[[col]]),numeric(1))))
}
# Missing numeric data must fail explicitly (not be silently interpreted as zero).
bad <- a
bad$price[1] <- NA_real_
badfile <- file.path(root,'bad.csv')
write.csv(bad,badfile,row.names=FALSE)
stopifnot(inherits(try(DIETCOST:::savedMealRead(badfile,cols),silent=TRUE),'try-error'))
unlink(root,recursive=TRUE)
cat("PASS: saved meal reports\n")
