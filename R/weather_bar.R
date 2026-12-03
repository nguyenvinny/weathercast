#' Create a Weather Temperature Bar Chart
#'
#' Creates a bar chart comparing daily maximum and minimum temperatures.
#'
#' @param data Weather data returned by get_weather().
#'
#' @return A ggplot2 bar chart.
#'
#' @examples
#' \dontrun{
#' weather <- get_weather("Gainesville, Florida")
#' weather_bar(weather)
#' }
#'
#' @export

weather_bar <- function(data) {

  # Clean weather data
  weather_data <- clean_weather(data)

  # Prepare data for plotting
  plot_data <- rbind(
    data.frame(
      date = weather_data$date,
      temperature = weather_data$temperature_max,
      type = "Maximum"
    ),
    data.frame(
      date = weather_data$date,
      temperature = weather_data$temperature_min,
      type = "Minimum"
    )
  )

  # Create bar chart
  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = date,
      y = temperature,
      fill = type
    )
  ) +
    ggplot2::geom_col(position = "dodge") +
    ggplot2::labs(
      title = paste(
        "Daily Temperatures -",
        unique(weather_data$location)
      ),
      x = "Date",
      y = "Temperature (\u00B0F)",
      fill = "Temperature"
    ) +
    ggplot2::theme_minimal()
}
