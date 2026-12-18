#'Calculates grouped results for a Monte Carlo Simulation
#'
#'Calculates a confidence interval for price and footprints obtained through a Monte Carlo Simulation, grouped by food groups. Supports the standard food groups and additional food groups. Prints a .xlsx file in the home directory.
#'@param path_file A string containing the path to the folder containing the .csv files created in the monteCarlo function, or its parent when exactly one run contains meal CSVs.
#'@param report_path A string containing the path to where the report will be saved.
#'@param confidence_interval A float. Must be either 0.01, 0.05 or 0.1.
#'@return No R object return, prints an Excel workbook.
#'@export
calculateGroupedResults <- function(path_file, report_path, confidence_interval){
  if (!(confidence_interval %in% c(0.01, 0.05, 0.1)))
    stop('Confidence interval must be either 0.01, 0.05 or 0.1!')
  if (!dir.exists(report_path)) stop('Report directory does not exist: ', report_path)
  files <- savedMealFiles(path_file)
  cols <- c('price', 'CF_gCO2eq', 'WF_l', 'EF_g_m2')
  # Only retain per-group aggregates, not all per-food data frames.
  summaries <- lapply(files, function(file) {
    meal <- savedMealRead(file, cols)
    lapply(cols, function(col) savedMealGroupedMetrics(meal, col))
  })
  file_name <- paste0('calculated_group_results_', format(Sys.time(), '%Y%m%d%H%M%S'), '.xlsx')
  for (i in seq_along(cols)) {
    values <- lapply(summaries, function(s) s[[i]])
    result <- savedMealStatistics(values, confidence_interval, 'group')
    sheet <- if (i == 1L) 'Price' else cols[i]
    write.xlsx(result, file.path(report_path, file_name), sheetName = sheet,
               row.names = FALSE, append = i > 1L)
  }
}
