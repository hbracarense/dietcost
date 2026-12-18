#' Difference calculator
#' 
#' Calculates difference between values of random meal plan created and targets logged.
#' @param val Value to be evalueted.
#' @param min Minimum constraint.
#' @param max Maximum constraint.
#' @return Difference.
#' @export
diff_calc <- function(val, min, max){
  ifelse(!is.na(min) & val < min, val - min,
         ifelse(!is.na(max) & val > max, val - max,
                ifelse(is.na(val) & (!is.na(min) | !is.na(max)), NA_real_, 0)))
}
