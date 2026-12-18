#' Nutrients data addition
#'
#' Adds nutrients data to foods dataframe.
#' Blank targets remain missing. For alcohol, discretionary foods and takeaway, a supplied percentage maximum overrides the sheet; NULL preserves the sheet value. An explicitly disabled group has both percentage bounds set to zero.
#' @param filepath Path in which the dataset, in .xlsx format, is stored..
#' @param allow_alcohol Boolean variable checking if alcohol is permitted. Default TRUE.
#' @param allow_discretionary Boolean variable checking if discretionary foods are permitted. Default TRUE.
#' @param allow_takeaway Boolean variable checking if takeaway is permitted. Default TRUE.
#' @param alcohol_perc_max Optional parameter. Defines maximum energy intake derived from alcohol.
#' @param discretionary_perc_max Optional parameter. Defines maximum energy intake derived from discretionary foods.
#' @param takeaway_perc_max Optional parameter. Defines maximum energy intake derived from takeaway.
#' @return Nutrient targets dataframe.
#' @export
createNutrientTargets <- function(filepath, allow_alcohol = TRUE, allow_discretionary = TRUE, allow_takeaway = TRUE, alcohol_perc_max = NULL, discretionary_perc_max = NULL, takeaway_perc_max = NULL){
  df <- upload_data(filepath, "nutrient_targets")
  standard_name_check(df, "individual", "diet")
  for (col in c("energy_mj_min", "energy_mj_max"))
    if (!col %in% names(df)) df[[col]] <- rep(NA_real_, nrow(df))
  check_match_individual_diet(df)
  check_nom_num_df(df[, !(names(df) %in% c("individual", "diet")), drop = FALSE])
  df <- energy_conversor(df, "energy_mj_min", "energy_mj_max")
  optional <- list(alcohol = list(allow_alcohol, alcohol_perc_max),
                   discretionary = list(allow_discretionary, discretionary_perc_max),
                   takeaway = list(allow_takeaway, takeaway_perc_max))
  for (group in names(optional)) {
    allow <- optional[[group]][[1]]
    override <- optional[[group]][[2]]
    lo <- paste0(group, "_perc_min")
    hi <- paste0(group, "_perc_max")
    df <- check_min_exists(df, allow, lo)
    if (!hi %in% names(df)) df[[hi]] <- rep(NA_real_, nrow(df))
    if (!isTRUE(allow)) {
      df[[lo]] <- rep(0, nrow(df))
      df[[hi]] <- rep(0, nrow(df))
    } else if (!is.null(override)) {
      df[[hi]] <- rep(checks_optional_food_groups(TRUE, override), nrow(df))
    }
    # No explicit override: keep the workbook value, including NA or zero.
  }
  message("Nutrient targets data added with success.")
  df
}
