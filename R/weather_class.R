
#' Create a Weather Data Object
#'
#' Converts a weather data frame into a weather_data object.
#'
#' @param data A weather data frame returned by get_weather().
#'
#' @return An object of class weather_data.
#'
#' @export
as_weather_data <- function(data) {

  if (!is.data.frame(data)) {
    stop("data must be a data frame.")
  }

  structure(
    data,
    class = c("weather_data", "data.frame")
  )
}


#' Print Weather Data
#'
#' Displays weather data with a descriptive heading.
#'
#' @param x An object of class weather_data.
#' @param ... Additional arguments passed to print().
#'
#' @return The weather data, invisibly.
#'
#' @export
print.weather_data <- function(x, ...) {

  location_name <- unique(x$location)

  cat("Weather Data for:", location_name, "\n")
  cat("Number of days:", nrow(x), "\n\n")

  NextMethod("print")
}
