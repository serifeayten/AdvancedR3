
#' Title
#'
#' @param data
#'
#' @returns A data.frame/tibble

create_table_descriptive_stats <- function(data) {
  data |>
    select(where(is.numeric)) |>
    pivot_longer(everything()) |>
    group_by(name) |>
    summarise(across(value, list(mean = mean, sd = sd)))
}

create_table_descriptive_stats(targets::tar_read(cv_risk))

