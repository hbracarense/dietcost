#' Starchy vegetables serves addition
#'
#' Optional explicit utility: fills missing starchy-vegetable maxima with 100. Does not overwrite defined values and is not called automatically.
#' @param df Dataframe.
#' @param starchy_name Starchy vegetables food group name. Default 'Starchy vegetables'.
#' @param serve_identifier Serve column identifier. Default 'serve'.
#' @param max_identifier Max column identifier. Default 'max'.
#' @return Food group dataframe with starchy vegetable minimum and maximum serves columns added.
#' @export
starchy_fill <- function(df,starchy_name, serve_identifier, max_identifier){
  # Explicit opt-in utility only: never overwrite an explicitly supplied zero.
  row <- which(df$food_group == starchy_name)
  for (column in which(grepl(serve_identifier, names(df)) & grepl(max_identifier, names(df)))) {
    absent <- row[is.na(df[[column]][row])]
    if (length(absent)) df[[column]][absent] <- 100
  }
  df
}
