#' Food group serves conversion
#' 
#' Converts food group serves dataframe to weekly values.
#' Only defined bounds are active; blank lower or upper bounds are not zero.
#' @param df Food group serves dataframe.
#' @param diet Chosen diet. Must be DIETNAME from 'constraints_DIETNAME_diet_food_groups' sheet in dataset.
#' @param individual Individual whose random meal plan will be created to. Can be one of man, woman, boy or girl.
#' @return Converted food group serves dataframe.
#' @examples
#' food_groups_wk <- convertWeeklyFoodGroups(DIETCOST::food_groups, 'C', 'man');
#' @export
convertWeeklyFoodGroups <- function(df, diet, individual){
  min <- paste0(individual, "_min_serve_", diet)
  max <- paste0(individual, "_max_serve_", diet)
  standard_name_check(df, "food_group", "food_group_id")
  if (!min %in% names(df)) df[[min]] <- rep(NA_real_, nrow(df))
  if (!max %in% names(df)) df[[max]] <- rep(NA_real_, nrow(df))
  targets <- data.frame(food_group_id = df$food_group_id,
                        food_group = df$food_group,
                        min = df[[min]],
                        max = df[[max]],
                        stringsAsFactors = FALSE)
  targets <- activeConstraintRows(targets)
  targets$min <- targets$min * 7
  targets$max <- targets$max * 7
  targets
}
