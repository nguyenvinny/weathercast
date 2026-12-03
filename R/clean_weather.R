#' Clean and Organize Weather Data
#'
#' Adds average temperature, weather descriptions,
#' and date information to retrieved weather data.
#'
#' @param data A data frame returned by get_weather().
#'
#' @return A cleaned data frame with additional weather variables.
#'
#' @examples
#' \dontrun{
#' weather <- get_weather("Gainesville, Florida")
#' clean_data <- clean_weather(weather)
#' }
#'
#' @export

clean_weather <- function(data) {

  # Check that input is a data frame
  if (!is.data.frame(data)) {
    stop("Input must be a data frame.")
  }

  # Check required columns
  required_columns <- c(
    "date",
    "temperature_max",
    "temperature_min",
    "precipitation",
    "wind_speed_max",
    "weather_code"
  )

  missing_columns <- setdiff(
    required_columns,
    names(data)
  )

  if (length(missing_columns) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }

  # Clean and organize weather information
  clean_data <- data |>
    dplyr::mutate(

      # Convert date into Date format
      date = as.Date(date),

      # Calculate average daily temperature
      temperature_avg = (
        temperature_max + temperature_min
      ) / 2,

      # Describe weather conditions
      weather_condition = dplyr::case_when(

        weather_code == 0 ~ "Clear sky",

        weather_code == 1 ~ "Mainly clear",

        weather_code == 2 ~ "Partly cloudy",

        weather_code == 3 ~ "Overcast",

        weather_code %in% c(45, 48) ~ "Fog",

        weather_code %in% c(51, 53, 55) ~ "Drizzle",

        weather_code %in% c(56, 57) ~ "Freezing drizzle",

        weather_code %in% c(61, 63, 65) ~ "Rain",

        weather_code %in% c(66, 67) ~ "Freezing rain",

        weather_code %in% c(71, 73, 75, 77) ~ "Snow",

        weather_code %in% c(80, 81, 82) ~ "Rain showers",

        weather_code %in% c(85, 86) ~ "Snow showers",

        weather_code %in% c(95, 96, 99) ~ "Thunderstorm",

        TRUE ~ "Unknown"
      )
    ) |>

    # Arrange observations by date
    dplyr::arrange(date)

  return(clean_data)
}
