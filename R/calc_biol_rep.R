#' Calculate Biological Replicate Summary Statistics
#'
#' Summarizes smoothed and raw optical density (OD600) measurements across
#' biological replicates grouped by user-specified experimental variables.
#'
#' @param df A data frame containing growth curve or endpoint OD600 data obtained from `load_cerillo()`.
#' @param groups Character vector of column names to group by. Defaults to
#'   `c("strain", "sugar", "condition", "time")`.
#' @param smoothed_col Name of the column containing smoothed OD600 values.
#'   Defaults to `"mean_smoothed_od600"`.
#' @param raw_col Name of the column containing raw OD600 values. Defaults to
#'   `"mean_od600"`.
#'
#' @return A tibble with summary statistics (`mean_ODS`, `mean_OD`, `sd_OD`,
#'   `reps`, and `sem_OD`) for each grouping combination.
#'
#' @importFrom dplyr group_by across all_of summarise
#' @importFrom rlang .data
#' @importFrom stats sd
#' @export
#'
#' @examples
#' \dontrun{
#' calc_biol_rep(growth_data)
#' calc_biol_rep(growth_data, groups = c("strain", "time"))
#' }
calc_biol_rep <- function(df,
                          groups = c("strain", "sugar", "condition", "time"),
                          smoothed_col = "mean_smoothed_od600",
                          raw_col = "mean_od600") {

  required_cols <- c(groups, smoothed_col, raw_col)
  missing_cols <- setdiff(required_cols, names(df))
  if (length(missing_cols) > 0) {
    stop("Missing columns in data frame: ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }

  grouped_df <- dplyr::group_by(df, dplyr::across(dplyr::all_of(groups)))

  dplyr::summarise(
    grouped_df,
    mean_ODS = mean(.data[[smoothed_col]], na.rm = TRUE),
    mean_OD  = mean(.data[[raw_col]], na.rm = TRUE),
    sd_OD    = stats::sd(.data[[smoothed_col]], na.rm = TRUE),
    reps     = sum(!is.na(.data[[smoothed_col]])),
    sem_OD   = .data[["sd_OD"]] / sqrt(.data[["reps"]]),
    .groups  = "drop"
  )
}
