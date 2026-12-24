#' @title Extract Age from Personal Identity Code
#' @description Calculate age in years, months, weeks or days from
#'    personal identity codes.
#' @inheritParams hetu
#' @param date Date at which age is calculated. If a vector is provided it
#'    must be of the same length as the \code{pin} argument.
#' @param timespan Timespan to use to calculate age. The possible timespans are:
#' \itemize{
#'   \item \code{years} (Default)
#'   \item \code{months}
#'   \item \code{weeks}
#'   \item \code{days}
#' }
#' @aliases hetu_age
#' @return Age as an integer vector.
#'
#' @examples
#' ex_pin <- c("010101-0101", "111111-111C")
#' pin_age(ex_pin, date = "2012-01-01")
#'
#' @importFrom checkmate assert_date assert_choice
#' @importFrom lubridate ymd interval years weeks days period
#'
#' @export
pin_age <- function(pin,
                    date = Sys.Date(),
                    timespan = "years",
                    allow.temp = FALSE) {

  date_name <- deparse(substitute(date))
  date <- as.Date(date)
  checkmate::assert_date(date, any.missing = FALSE)
  checkmate::assert_choice(timespan, choices = c("years",
                                                 "months",
                                                 "weeks",
                                                 "days"))

  if (length(date) == 1) {
    message("The age in ", timespan, " has been calculated at ",
            as.character(date), ".")
  } else if (length(date) == length(pin)) {
    message("The age is calculated relative to the '",
            date_name, "' date")
  } else {
    stop("Multiple dates used.")
  }
  # allow.temp = TRUE makes hetu() return one row per input PIN, so the rows
  # stay aligned with pin and date. Temporary PINs are excluded below unless
  # they are explicitly allowed.
  hetuframe <- hetu(pin, allow.temp = TRUE)
  date <- lubridate::ymd(date)

  valid_pin <- hetuframe$valid.pin
  if (!allow.temp) {
    valid_pin <- valid_pin & !hetuframe$is.temp
  }
  valid_diff <- !is.na(valid_pin) & valid_pin
  if (length(date) > 1) {
    valid_diff <- valid_diff & !is.na(date)
    date <- date[valid_diff]
  }

  all_age <- rep(as.integer(NA), length(pin))
  if (!any(valid_diff)) {
    return(all_age)
  }

  pin_dates <- as.Date(hetuframe$date[valid_diff])

  diff <- lubridate::interval(pin_dates, date)

  timespan_lubridate <-
    switch(timespan,
           "years" = lubridate::years(1),
           "months" = lubridate::period(months = 1),
           "weeks" = lubridate::weeks(1),
           "days" = lubridate::days(1))

  age <- suppressMessages(as.integer(diff %/% timespan_lubridate))
  if (any(date < pin_dates)) warning("Negative age(s).")

  all_age[valid_diff] <- age
  all_age
}

#' @rdname pin_age
#' @examples
#' ex_pin <- c("010101-0101", "111111-111C")
#' hetu_age(ex_pin, date = "2012-01-01")
#' @export
hetu_age <- pin_age
