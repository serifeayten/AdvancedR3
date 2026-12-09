
#' Calculate descriptive statistics of each variable.
#'
#' @param data The CV risk dataset.
#'
#' @return A data.frame/tibble.
#'
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.numeric)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd)))
}



#' Plot for basic counts of variables in the CV risk data.
#'
#' @param data The CV risk dataset.
#'
#' @returns A plot object.

create_plot_counts <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.logical)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    ggplot2::ggplot(ggplot2::aes(x = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name))
}

#' Fit the model to the data and get the results.
#'
#' @param data The data to fit.
#' @param model The formula.
#'
#' @returns A tibble of the results.


fit_model <- function(data, model) {
  subsetted_data <- data |>
    select(all.vars(model))

  transformed_data <- subsetted_data |>
    mutate(
      across(where(is.numeric), \(x) as.vector(scale(x)))
    )

  fitted_model <- glm(
    formula = model,
    data = transformed_data,
    family = binomial(link = logit)
  )

  fitted_model |>
    broom::tidy(exponentiate = TRUE) |>
    mutate(
      model = deparse(model, width.cutoff = 200), .before = everything()
    )
}

