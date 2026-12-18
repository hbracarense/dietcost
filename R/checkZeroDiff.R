#' All zero difference check
#' 
#' Checks if differences dataframe is all zeroes.
#' @param diff Differences dataframe
#' @return Boolean. TRUE if all zeroes, FALSE otherwise.
#' @export
checkZeroDiff <- function(diff){
  return(isTRUE(all(diff$value == 0)))
}
