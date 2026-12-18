#' General difference calculation
#' 
#' Applies difference calculation to entire dataset.
#' Missing bounds are unconstrained; defined targets without calculated values are rejected. Undefined calculated values do not pass validation.
#' @param df_target Constraints dataframe.
#' @param df_nutrients Nutrients/serves from random meal plan dataframe.
#' @param merge_col Column to join both dataframes.
#' @return Differences dataframe.
#' 
#' @export
getDifference <- function(df_target, df_nutrients, merge_col){
  for (col in merge_col) {
    standard_name_check(df_target, col)
    standard_name_check(df_nutrients, col)
  }
  standard_name_check(df_nutrients, "value")
  df_target <- activeConstraintRows(df_target)
  if (anyDuplicated(df_target[, merge_col, drop = FALSE]) ||
      anyDuplicated(df_nutrients[, merge_col, drop = FALSE]))
    stop("Duplicate identifiers in constraint comparison.")
  missing <- dplyr::anti_join(df_target, df_nutrients, by = merge_col)
  if (nrow(missing)) stop("Missing calculated values for a defined target.")
  df <- dplyr::left_join(df_target, df_nutrients, by = merge_col)
  val <- suppressWarnings(as.numeric(df$value))
  # Undefined candidate values remain NA (not a successful constraint check).
  val[!is.finite(val)] <- NA_real_
  df$value <- diff_calc(val, df$min, df$max)
  df[, setdiff(names(df), c("min", "max")), drop = FALSE]
}
