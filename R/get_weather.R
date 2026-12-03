#' Retrieve Weather Data for a Location
#'
#' Retrieves daily weather forecast data from the Open-Meteo API
#' using a city name.
#'
#' @param location A city name, such as "Gainesville, Florida".
#' @param days Number of forecast days to retrieve (1 to 16).
#' @param units Temperature units: "celsius" or "fahrenheit".
#'
#' @return A data frame containing daily weather information.
#'
#' @examples
#' \dontrun{
#' weather <- get_weather("Gainesville, Florida")
#' head(weather)
#' }
#'
#' @export

get_weather <- function(location,
                        days = 7,
                        units = "fahrenheit") {

  # Check location
  if (missing(location) ||
      !is.character(location) ||
      length(location) != 1 ||
      is.na(location) ||
      !nzchar(trimws(location))) {
    stop("Please enter a valid location.")
  }

  # Check forecast days
  if (length(days) != 1 ||
      is.na(days) ||
      !is.numeric(days) ||
      days < 1 ||
      days > 16 ||
      days != floor(days)) {
    stop("Days must be a whole number between 1 and 16.")
  }

  # Check temperature units
  units <- match.arg(
    units,
    choices = c("fahrenheit", "celsius")
  )

  # Step 1: Find the location coordinates
  geo_response <- httr2::request(
    "https://geocoding-api.open-meteo.com/v1/search"
  ) |>
    httr2::req_url_query(
      name = location,
      count = 1,
      language = "en",
      format = "json"
    ) |>
    httr2::req_perform()

  geo_data <- httr2::resp_body_json(
    geo_response,
    simplifyVector = TRUE
  )

  # Check whether location was found
  if (is.null(geo_data$results) ||
      nrow(as.data.frame(geo_data$results)) == 0) {
    stop("Location not found. Please check the city name.")
  }

  latitude <- geo_data$results$latitude[1]
  longitude <- geo_data$results$longitude[1]

  # Step 2: Retrieve weather data
  weather_response <- httr2::request(
    "https://api.open-meteo.com/v1/forecast"
  ) |>
    httr2::req_url_query(
      latitude = latitude,
      longitude = longitude,
      daily = paste(
        "temperature_2m_max",
        "temperature_2m_min",
        "precipitation_sum",
        "wind_speed_10m_max",
        "weather_code",
        sep = ","
      ),
      forecast_days = days,
      temperature_unit = units,
      timezone = "auto"
    ) |>
    httr2::req_perform()

  weather_data <- httr2::resp_body_json(
    weather_response,
    simplifyVector = TRUE
  )

  # Step 3: Convert the response into a data frame
  weather_df <- as.data.frame(weather_data$daily)

  # Rename columns
  names(weather_df) <- c(
    "date",
    "temperature_max",
    "temperature_min",
    "precipitation",
    "wind_speed_max",
    "weather_code"
  )

  # Add location information
  weather_df$location <- location
  weather_df$latitude <- latitude
  weather_df$longitude <- longitude

  # Return weather data
  return(weather_df)
}
