# Generate the example food group data.
# Run from the package root. Use the current source, not the installed package.
stopifnot(file.exists("DESCRIPTION"),
          file.exists("inst/extdata/dataset.xlsx"))
pkgload::load_all(path = ".", export_all = FALSE)

filepath <- "inst/extdata/dataset.xlsx"

redmeat_ids <- c(71003, 71008, 71041, 81005, 81021,
                 81022, 81026, 81027, 81029)
diets <- c("C", "PF", "H")

foods <- DIETCOST::foodData(
  filepath = filepath,
  redmeat_ids = redmeat_ids,
  diets = diets,
  max_scale = 2,
  period_scale = 1
)

food_groups <- DIETCOST::foodGroupData(
  filepath = filepath,
  df_foods = foods,
  diets = diets
)

# A temporary output directory may be supplied for reproducibility checks.
output_dir <- getOption("DIETCOST.data_raw_output_dir", "data")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
save(food_groups, file = file.path(output_dir, "food_groups.rda"),
     compress = "bzip2")
