#' Nutrient targets conversion
#' 
#' Converts nutrient targets dataframe to weekly values.
#' Missing targets are inactive; a single defined bound is enforced.
#' @param df Nutrient targets dataframe.
#' @param diet Chosen diet. Must be DIETNAME from 'constraints_DIETNAME_diet_foods' sheet in dataset.
#' @param person Individual whose random meal plan will be created to. Can be one of man, woman, boy or girl.
#' @param nutrient_constraints Optional parameter. Vector of nutrients column names to be used if not all nutrients are to be used as constraints.
#' @return Converted nutrient targets dataframe.
#' @examples
#' nutrient_targets_wk <- convertWeeklyNutrientTargets(DIETCOST::nutrient_targets, 'C', 'man')
#' @export
convertWeeklyNutrientTargets <- function(df, diet, person, nutrient_constraints = NULL){
  permitted_individuals(data.frame(individual = person))
  standard_name_check(df, "individual", "diet")
  df <- df[which(df$diet == diet & df$individual == person), , drop = FALSE]
  if (nrow(df) != 1L) stop("Exactly one nutrient target row is required for the selected person and diet.")
  cols <- grep("_(min|max)$", names(df), value = TRUE)
  cols <- cols[!grepl("_serves?_", cols)]
  # Keep the historical max-column order, and also support min-only columns.
  keys <- unique(c(sub("_max$", "", grep("_max$", cols, value = TRUE)),
                   sub("_min$", "", grep("_min$", cols, value = TRUE))))
  values <- function(key, suffix) {
    col <- paste0(key, suffix)
    if (!col %in% names(df)) return(NA_real_)
    raw <- df[[col]][1L]
    val <- suppressWarnings(as.numeric(raw))
    if (!is.na(raw) && !is.finite(val)) stop("Invalid nutrient target: ", col)
    if (grepl("_perc$", key)) val else val * 7
  }
  targets <- data.frame(nutrient = constraintNutrientName(keys),
                        min = vapply(keys, values, numeric(1), suffix = "_min"),
                        max = vapply(keys, values, numeric(1), suffix = "_max"),
                        stringsAsFactors = FALSE)
  if (!is.null(nutrient_constraints)) {
    requested <- constraintNutrientName(nutrient_constraints)
    if (any(!requested %in% targets$nutrient))
      stop("Unknown nutrient constraint: ", paste(setdiff(requested, targets$nutrient), collapse = ", "))
    targets <- targets[targets$nutrient %in% requested, , drop = FALSE]
  }
  if (anyDuplicated(targets$nutrient)) stop("Duplicate nutrient targets.")
  activeConstraintRows(targets)
}
