#'Calculates results for a Monte Carlo Simulation
#'
#'Calculates a confidence interval for several parameters obtained through a Monte Carlo Simulation. Supports the standard food groups and additional food groups. Prints a .xlsx file in the home directory.
#'@param path_file A string containing the path to the folder containing the .csv files created in the monteCarlo function, or its parent when exactly one run contains meal CSVs.
#'@param report_path A string containing the path to where the report will be saved.
#'@param confidence_interval A float. Must be either 0.01, 0.05 or 0.1.
#'@return No R object return, prints an Excel workbook.
#'@export
calculateResults <- function(path_file, report_path, confidence_interval){
  if (!(confidence_interval %in% c(0.01, 0.05, 0.1)))
    stop('Confidence interval must be either 0.01, 0.05 or 0.1!')
  if (!dir.exists(report_path)) stop('Report directory does not exist: ', report_path)
  files <- savedMealFiles(path_file)
  cols <- c('energy_kj_g', 'fat_g', 'sat_fat_g', 'CHO_g', 'sugars_g',
            'protein_g', 'fibre_g', 'sodium_mg', 'intake', 'serves',
            'price', 'CF_gCO2eq', 'WF_l', 'EF_g_m2')
  values <- lapply(files, function(file) savedMealMetrics(savedMealRead(file, cols)))
  df_results <- savedMealStatistics(values, confidence_interval, 'item')
  file_name <- paste0('calculated_results_', format(Sys.time(), '%Y%m%d%H%M%S'), '.xlsx')
  write.xlsx(df_results, file.path(report_path, file_name), sheetName = 'Results', row.names = FALSE)
}
