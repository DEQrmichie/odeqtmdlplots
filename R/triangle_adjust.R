#' Adjust a temperature time series to attain a maximum target temperature
#'
#' The function reduces temperatures in a time series such that the temperatures
#' within a specified seasonal period attain a target temperature.
#' Temperatures in the seasonal period are scaled down using a triangular
#' shaped scaling pattern where the greatest temperature reduction occurs around
#' the days of the maximum temperature and smaller adjustments occur near the start
#' and end of the season. This approach will maintain a similar seasonal and daily
#' temperature pattern as the input data.
#'
#' This function applies a temperature adjustment over time using a triangular
#' scaling pattern. It takes a time series of POSIXct date times (datetime),
#' corresponding temperature values (t), a start date (datestart), an end date (enddate),
#' and a target temperature (target). The function first identifies the maximum
#' temperature in the series and the day it occurs. If more than one day has the
#' maximum value (ties), the earliest date in that year is used. This day becomes the peak of the
#' triangular scaling pattern. It then computes the maximum temperature reduction (t_reduction)
#' needed to attain the target. A triangular scaling factor is computed that linearly
#' scales values between 0 and 1 according to their position within the seasonal period.
#' Specifically, values remain 0 before the start date in the same year, increase linearly from 0
#' at the start date to 1 on the date of the maximum temperature, then decrease
#' linearly back to 0 at the end date and any date after that in the same year.
#' If the maximum temperature occurs on the start or end date, the
#' scaling pattern is in the form of a right triangle.
#'
#' Finally, each temperature is adjusted by reducing it according to the scaling
#' factor and the maximum reduction. The values in t are reduced using
#' t - (t_reduction * scaling factor). If any temperature values within the seasonal period
#' still exceed the target after adjustment, all the temperatures on that day are further reduced
#' equally so the maximum temperature on that day attains the target.
#'
#'
#' @param datetime vector of POSIXct datetime
#' @param t vector of temperature values
#' @param target the target maximum not to exceed.
#' @param datestart date to start adjustments in character format "mm-dd"
#' @param dateend date to end seasonal adjustments in character format "mm-dd"
#' @export

triangle_adjust <- function(datetime, t, target, datestart, dateend) {

  # Testing
  #datetime <- df$datetime
  #t <- df$tin
  #target <- 18
  #datestart <- "04-01"
  #dateend <- "11-15"

  df <- data.frame(datetime = datetime, t = t) %>%
    dplyr::mutate(date = format(datetime, format = "%Y-%m-%d"),
                  doy = lubridate::yday(datetime),
                  year = lubridate::year(datetime))

  LU_target_year <- df |>
    dplyr::group_by(date, doy, year) |>
    dplyr::summarise(t_max = max(t, na.rm = TRUE)) |>
    dplyr::ungroup() |>
    dplyr::arrange(year, doy) |>
    dplyr::mutate(s = lubridate::yday(lubridate::ymd(paste0(year,"-", datestart))),
                  e = lubridate::yday(lubridate::ymd(paste0(year,"-", dateend))),
                  adjust_window = dplyr::if_else(doy >= s & doy <= e, TRUE, FALSE)) |>
    dplyr::filter(adjust_window) |>
    dplyr::group_by(year) |>
    dplyr::slice_max(t_max, with_ties = FALSE, n = 1) |>
    dplyr::ungroup() |>
    dplyr::mutate(reduction = dplyr::if_else(target >= t_max, 0, t_max - target)) |>
    dplyr::select(year, s , m = doy, e, reduction, t_max)

  df2 <- dplyr::left_join(df, LU_target_year, by = dplyr::join_by(year)) |>
    dplyr::mutate(adjust_window = dplyr::case_when(doy >= s & doy <= e ~ TRUE,
                                                   TRUE ~ FALSE),
                  scale =  dplyr::case_when(adjust_window & doy == m ~ 1,
                                            adjust_window & doy < m ~ (doy - s) / (m - s),
                                            adjust_window & doy > m ~ 1 - (doy - m) / (e - m),
                                            TRUE ~ 0),
                  t_adj = t - dplyr::case_when(adjust_window ~ reduction * scale,
                                               TRUE ~ 0)) |>
    dplyr::group_by(date) |>
    dplyr::mutate(t_adj = dplyr::case_when(unique(adjust_window) & max(t_adj, na.rm = TRUE) > target ~ t_adj - (max(t_adj, na.rm = TRUE) - target),
                                           TRUE ~ t_adj))

  return(df2$t_adj)

}
