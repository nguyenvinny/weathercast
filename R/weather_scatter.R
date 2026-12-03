#' Create a Weather Scatterplot
#'
#' Compares average daily temperature with precipitation.
#'
#' @param data Weather data returned by get_weather().
#'
#' @return A ggplot2 scatterplot.
#'
#' @examples
#' \dontrun{
#' weather <- get_weather("Gainesville, Florida")
#' weather_scatter(weather)
#' }
#'
#' @export

weather_scatter <- function(data) {

  weather_data <- clean_weather(data)

  ggplot2::ggplot(
    weather_data,
    ggplot2::aes(
      x = temperature_avg,
      y = precipitation
    )
  ) +
    ggplot2::geom_point(
      color = "darkblue",
      size = 3
    ) +
    ggplot2::labs(
      title = "Temperature vs. Precipitation",
      x = "Average Temperature (\u00B0F)",
      y = "Precipitation"
    ) +
    ggplot2::theme_minimal()
}
