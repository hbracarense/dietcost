# Generate the example nutrient targets using workbook defaults.
# Run from the package root. Use the current source, not the installed package.
stopifnot(file.exists("DESCRIPTION"),
          file.exists("inst/extdata/dataset.xlsx"))
pkgload::load_all(path = ".", export_all = FALSE)

filepath <- "inst/extdata/dataset.xlsx"

nutrient_targets <- DIETCOST::createNutrientTargets(
  filepath = filepath,
  allow_takeaway = FALSE
)

# A temporary output directory may be supplied for reproducibility checks.
output_dir <- getOption("DIETCOST.data_raw_output_dir", "data")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
save(nutrient_targets, file = file.path(output_dir, "nutrient_targets.rda"),
     compress = "bzip2")
