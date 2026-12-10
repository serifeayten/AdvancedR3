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
    dplyr::select(all.vars(model))

  transformed_data <- subsetted_data |>
    dplyr::mutate(
      across(where(is.numeric), \(x) as.vector(scale(x)))
    )

  fitted_model <- glm(
    formula = model,
    data = transformed_data,
    family = binomial(link = logit)
  )

  fitted_model |>
    broom::tidy(exponentiate = TRUE) |>
    dplyr::mutate(
      model = deparse(model, width.cutoff = 200), .before = everything()
    )
}

data <- tar_read(cv_risk)

#' Fit all models to a given data frame
#'
#' @param data The data frame to the fit the models to
#'
#' @returns A data frame with results from all models

fit_all_models <- function(data) {
  list(
    outcome_death ~ score2_10y,
    outcome_death ~ ascvd_pce_10y,
    outcome_death ~ score2_10y + age + gender,
    outcome_death ~ ascvd_pce_10y + age + gender,
    outcome_any_cv_event ~ score2_10y,
    outcome_any_cv_event ~ ascvd_pce_10y + age + gender
  ) |>
    purrr::map(\(model) fit_model(data, model)) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      outcome = stringr::word(model, 1),
      predictor = stringr::word(model, 3),
      .before = tidyselect::everything()
    ) |>
    mutate(across(
      where(is.numeric),
      \(x) round(x, digits = 2)
    )) |>
    mutate(
      adjustments = map_chr(model, \(model) {
        word(model, start = 5:20) |>
          str_subset("\\+", negate = TRUE) |>
          str_c(collapse = ", ")
      }),
      estimate_se = glue::glue("{estimate} ({std.error})"),
      .after = model
    ) |>
    dplyr::filter(predictor == term) |>
    dplyr::select(-term, -statistic, -p.value, -estimate, -std.error, -model) |>
    dplyr::rename(
      `Estimate (SE)` = estimate_se,
      Outcome = outcome,
      Predictor = predictor
    )
}
