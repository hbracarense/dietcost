#' Percentage values calculator
#' 
#' Calculates percentage nutrient values.
#' @param df_nutri Nutrient constraints dataframe.
#' @param df_meal Random meal plan
#' @return Percentage dataframe.
#' 
#' @export
getPerc <- function(df_nutri, df_meal){
  f1 <- 37.7
  f2 <- 16.7
  alcohol_id <- ifelse('Alcohol' %in% df_meal$food_group,
                       unique(df_meal$food_group_id[df_meal$food_group == 'Alcohol']),
                       0)
  discretionary_id <- ifelse('Discretionary foods' %in% df_meal$food_group,
                             unique(df_meal$food_group_id[df_meal$food_group == 'Discretionary foods']),
                             0)
  takeaway_id <- ifelse('Takeaway' %in% df_meal$food_group,
                        unique(df_meal$food_group_id[df_meal$food_group == 'Takeaway']),
                        0)
  if('fat' %in% df_nutri$nutrient && 'energy' %in% df_nutri$nutrient){
    df_nutri[nrow(df_nutri)+1,] <- c('fat_perc',(as.numeric(df_nutri$value[df_nutri$nutrient == 'fat'])*f1/as.numeric(df_nutri$value[df_nutri$nutrient == 'energy']))*100)
  }
  
  if('sat_fat' %in% df_nutri$nutrient && 'energy' %in% df_nutri$nutrient){
    df_nutri[nrow(df_nutri)+1,] <- c('sat_fat_perc',(as.numeric(df_nutri$value[df_nutri$nutrient == 'sat_fat'])*f1/as.numeric(df_nutri$value[df_nutri$nutrient == 'energy']))*100)
  }
  
  if('CHO' %in% df_nutri$nutrient && 'energy' %in% df_nutri$nutrient){
    df_nutri[nrow(df_nutri)+1,] <- c('CHO_perc',(as.numeric(df_nutri$value[df_nutri$nutrient == 'CHO'])*f2/as.numeric(df_nutri$value[df_nutri$nutrient == 'energy']))*100)
  }
  
  if('protein' %in% df_nutri$nutrient && 'energy' %in% df_nutri$nutrient){
    df_nutri[nrow(df_nutri)+1,] <- c('protein_perc',(as.numeric(df_nutri$value[df_nutri$nutrient == 'protein'])*f2/as.numeric(df_nutri$value[df_nutri$nutrient == 'energy']))*100)
  }
  
  if('sugars' %in% df_nutri$nutrient && 'energy' %in% df_nutri$nutrient){
    df_nutri[nrow(df_nutri)+1,] <- c('sugars_perc',(as.numeric(df_nutri$value[df_nutri$nutrient == 'sugars'])*f2/as.numeric(df_nutri$value[df_nutri$nutrient == 'energy']))*100)
  }
  
  if ('energy' %in% df_nutri$nutrient) {
    energy_total <- as.numeric(df_nutri$value[df_nutri$nutrient == 'energy'])

    group_energy_perc <- function(group_id) {
      if (group_id == 0) return(0)
      idx <- df_meal$food_group_id == group_id
      energy_group <- sum((df_meal$energy_kj_g[idx] / 100) * df_meal$intake[idx])
      # A zero-energy candidate has undefined percentages; retain the
      # existing macronutrient treatment rather than aborting the search.
      if (!is.finite(energy_total) || energy_total <= 0) return(NA_real_)
      return(energy_group / energy_total * 100)
    }

    df_nutri[nrow(df_nutri)+1,] <- c('alcohol_perc', group_energy_perc(alcohol_id))
    df_nutri[nrow(df_nutri)+1,] <- c('discretionary_perc', group_energy_perc(discretionary_id))
    df_nutri[nrow(df_nutri)+1,] <- c('takeaway_perc', group_energy_perc(takeaway_id))
  }
  return(df_nutri)
}