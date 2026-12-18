#' Minimum intake food groups check
#'
#' Adds a missing minimum as NA for permitted groups, or zero for disabled groups.
#' @param df Dataframe.
#' @param check Boolean variable to permit optional food group.
#' @param col Minimum percentage intake column name.
#' @return Dataframe.
#' @export
check_min_exists <- function(df, check, col){
  if (!col %in% names(df)) df[[col]] <- rep(if (isTRUE(check)) NA_real_ else 0, nrow(df))
  df
}
