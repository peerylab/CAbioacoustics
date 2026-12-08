
#' Write effort pipeline csv files
#'
#' @param df Data frame of effort
#' @param output_dir Where to save it
#'
#' @return csv files of effort (i.e., row for each flac file)
#' @export
#'
#' @examples

cb_write_pipeline_batches <- function(df, output_dir) {

  region <- unique(df$region)
  study <- unique(df$study_type)
  csv_num <- unique(df$csv_num)

  filename <- paste(region, study, csv_num, sep = "_")

  write.table(
    dplyr::select(df, file_name),
    file.path(output_dir, paste0(filename, ".csv")),
    row.names = FALSE,
    col.names = FALSE,
    quote = FALSE
  )
}
