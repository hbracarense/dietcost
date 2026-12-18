# Internal target normalization, used by group/nutrient converters and comparisons.
activeConstraintRows <- function(df) {
  standard_name_check(df, "min", "max")
  for (col in c("min", "max")) {
    raw <- df[[col]]
    val <- suppressWarnings(as.numeric(raw))
    if (any(!is.na(raw) & !is.finite(val))) stop("Invalid numeric constraint: ", col)
    df[[col]] <- val
  }
  keep <- !is.na(df$min) | !is.na(df$max)
  df <- df[keep, , drop = FALSE]
  if (any(!is.na(df$min) & !is.na(df$max) & df$min > df$max))
    stop("Minimum constraint exceeds maximum.")
  df
}

# Exact nutrient identifiers shared by target names and user constraint names.
constraintNutrientName <- function(x) {
  x <- sub("_(min|max)$", "", x)
  x <- sub("_(kj_g|kj|mgrams|grams|mg|g)$", "", x)
  x
}
