#' Resamples data to the desired length, while keeping in mind seasonal trends.
#'
#' This functions resamples data per year using spline interpolation, while rolling over into the next year. This allows for the use of seasonal disease incidence.
#'
#' @param data A data.frame containing the raw data.
#' @param desired_n The desired number of intervals per year, or "week" for 52 or "month" for 12.
#' @param year_var Column containing the years.
#' @param sub_var Column containing the subdivision, i.e. the month or the week.
#' @param n Column containing the incidence.
#' @param group_by Group by query, if required.
#' @param smoothing Smoothing function to apply to the data before spline interpolation.
#' @param ... Additional arguments for the smoothing function.
#'
#' @returns A data.frame of similar design as the one supplied, but resampled to the desired length.
#' @importFrom dplyr group_keys
#' @importFrom dplyr group_by
#' @importFrom dplyr group_rows
#' @importFrom dplyr arrange
#' @importFrom dplyr bind_rows
#' @importFrom dplyr select
#' @export
#'
#' @examples
#' testdata = data.frame(week=c(1:52, 1:53, 1:52),
#'   year=c(rep(2022, 52), rep(2023, 53), rep(2024, 52)),
#'   n=runif(157, min=50, max=100))
#'
#' resampled = resample_incidence(testdata, "week", "year", "week", smoothing=runmed, k=3)
#'
#' library(tidyverse)
#' ggplot(testdata, aes(x=week, y=n)) %>%
#'   geom_line(color="blue") %>%
#'   geom_line(color="red", data=resampled)
#'   facet_wrap(vars(year))
resample_incidence = function (data, desired_n="week", year_var="jaar", sub_var="week", n="n", group_by=NULL, smoothing=NULL, ...) {
  if (desired_n == "week") desired_n = 52
  else if (desired_n == "month") desired_n = 12
  else if (!is.numeric(desired_n)) error("desired_n must be numeric or a valid keyword")

  if (!year_var %in% colnames(data) || !sub_var %in% colnames(data) || !n %in% colnames(data)) error("Given variables are not in the dataset.")

  data$.y = data[[year_var]]
  data$.s = data[[sub_var]]
  data$.n = data[[n]]

  half_n = floor(desired_n / 2)

  if (is.null(group_by)) {
    years_over = data$.y[data$.s > desired_n]
    for (yr in years_over) {
      data_subset = data[(data$.y == yr & data$.s >= half_n) | (data$.y == yr + 1 & data$.s < half_n),]
      spline_source = data_subset$.n
      if (!is.null(smoothing)) {
        spline_source = do.call(smoothing, list(data_subset$.n, ...))
      }
      data_replacement = spline(1:nrow(data_subset), spline_source, n=nrow(data_subset)-1) |>
        as.data.frame()
      data_replacement$y[data_replacement$y < 0] = 0 # negative is impossible, this is incidence
      data_replacement$x = data_subset$.s[data_subset$.s <= desired_n]
      colnames(data_replacement) = c(".s", ".n")
      data_replacement$.y = data_subset$.y[data_subset$.s <= desired_n]

      data = data[!((data$.y == yr & data$.s >= half_n) | (data$.y == yr + 1 & data$.s < half_n)),]
      data = dplyr::bind_rows(data, data_replacement)
    }
  } else {
    data = eval(parse(text=paste0("data |> dplyr::group_by(", group_by, ")")))
    keys = dplyr::group_keys(data)

    new_data = data.frame()
    for (i in 1:n_groups(data)) {
      data_group = data[dplyr::group_rows(data)[[i]],]

      years_over = data_group$.y[data_group$.s > desired_n]
      for (yr in years_over) {
        data_subset = data_group[(data_group$.y == yr & data_group$.s >= half_n) | (data_group$.y == yr + 1 & data_group$.s < half_n),]
        spline_source = data_subset$.n
        if (!is.null(smoothing)) {
          spline_source = do.call(smoothing, list(data_subset$.n, ...))
        }
        data_replacement = spline(1:nrow(data_subset), spline_source, n=nrow(data_subset)-1) |>
          as.data.frame()
        data_replacement$y[data_replacement$y < 0] = 0 # negative is impossible, this is incidence
        data_replacement$x = data_subset$.s[data_subset$.s <= desired_n]
        colnames(data_replacement) = c(".s", ".n")
        data_replacement$.y = data_subset$.y[data_subset$.s <= desired_n]

        data_group = data_group[!((data_group$.y == yr & data_group$.s >= half_n) | (data_group$.y == yr + 1 & data_group$.s < half_n)),]
        data_group = bind_rows(data_group, data_replacement |> cbind(keys[i,]))
      }

      new_data = dplyr::bind_rows(new_data, data_group)
    }

    data = new_data
  }

  data[[year_var]] = data$.y
  data[[sub_var]] = data$.s
  data[[n]] = data$.n

  return(data |> dplyr::arrange(.y, .s) |> dplyr::select(-c(".y", ".s", ".n")))
}
