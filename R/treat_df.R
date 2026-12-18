#' Pre-treatment of constraint data
#'
#' Pre-treatment of constraints dataframe.
#' @param df Dataframe to be treated.
#' @param min_identifier Minimum value column identifier. 'Min' in standard dataset.
#' @param max_identifier Maximum value column identifier. 'Max' in standard dataset.
#' @param suffix Suffix to be added to column name.
#' @param max_scale Maximum bound multiplier, usually 2.
#' @param override_min If is not null, overrides all minimum values.
#' @param period_scale Multiplier for individual food bounds: 1 for weekly inputs (default); 2 reproduces the historical multiplier. Does not change the seven-day target horizon.
#' @return Treated dataframe.
#' @export
treat_df <- function(df, min_identifier, max_identifier, suffix, max_scale, override_min, period_scale = 1){
  if (!is.numeric(period_scale) || length(period_scale) != 1L || !is.finite(period_scale) || period_scale <= 0) stop("period_scale must be a positive finite number.")
  df_max <- df[,grepl(max_identifier, names(df)), drop = FALSE] %>% replace(is.na(.), 0)
  df_max[] <- lapply(df_max, FUN = function(x) if (is.numeric(x)) return(x * period_scale * max_scale) else return(x))
  df_id = df[,c('food_id','serve_size')]
  df_min <- df[,grepl(min_identifier, names(df)), drop = FALSE] %>% replace(is.na(.), 0)
  if (is.null(override_min)){
    df_min[] <- lapply(df_min, FUN = function(x) if (is.numeric(x)) return(x * period_scale) else return(x))
  } else{
    df_min[] <- lapply(df_min, FUN = function(x) x = override_min)
    message(paste("All food min overriden to", override_min))
  }
  df <- data.frame(cbind(df_id,df_min, df_max))
  col1 = 'serve_size'
  df <- df %>% rename_with(~paste0(.,suffix),UQ(sym(col1)):UQ(sym(colnames(df)[ncol(df)])))
  rm(df_max)
  rm(df_min)
  rm(df_id)
  return(df)
}
