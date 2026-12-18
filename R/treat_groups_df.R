#' Treatment of food group constraints dataframe
#'
#' Converts weekly food group serves to daily and adds diet suffix to column names.
#' @param df Dataframe.
#' @param suffix Suffix to be added to column.
#' @return Treated food group dataframe.
#' @export
treat_groups_df <- function(df, suffix){
  cols <- setdiff(names(df), "food_group")
  df[cols] <- lapply(df[cols], function(x) as.numeric(x)/7)
  icol <- which(names(df) %in% 'food_group')
  colnames(df)[-icol] <- paste(colnames(df)[-icol],suffix,sep = '_')
  return(df)
}