#' Random deletion
#'
#' Randomly deletes a food.
#' @param df Dataframe.
#' @param column Column from which decision about removal of values will be made.
#' @param condition Condition that, if is true, will enable radom removal.
#' @return Random meal plan
random_plan <- function(df, column, condition){
  eligible <- which(df[[column]] %in% condition)
  if (length(eligible)) {
    remove <- eligible[runif(length(eligible)) > 0.4]
    if (length(remove)) df <- df[-remove, , drop = FALSE]
  }
  df
}
