#' Optional food groups check
#'
#' If allowed, validates an explicit maximum; NULL leaves the source target unchanged. If disabled, returns zero.
#' @param check Boolean variable to permit optional food group.
#' @param value Maximum percentage of energy intake from optional food group.
#' @return Maximum percentage of energy intake from optional food group.
#' @export
checks_optional_food_groups <- function(check, value){
  if (!isTRUE(check)) return(0)
  if (is.null(value)) return(NULL)
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value) ||
      value < 0 || value > 100) stop("Optional-group maximum must be between 0 and 100.")
  value
}
