#' Create a Weather Temperature Histogram
#'
#' Displays the distribution of average daily temperatures.
#'
#' @param data Weather data returned by get_weather().
#'
#' @return A ggplot2 histogram.
#'
#' @examples
#' \dontrun{
#' weather <- get_weather("Gainesville, Florida")
#' weather_hist(weather)
#' }
#'
#' @export

weather_hist <- function(data) {

  weather_data <- clean_weather(data)

  ggplot2::ggplot(
    weather_data,
    ggplot2::aes(x = temperature_avg)
  ) +
    ggplot2::geom_histogram(
      bins = 10,
      fill = "steelblue",
      color = "white"
    ) +
    ggplot2::labs(
      title = "Distribution of Average Temperatures",
      x = "Average Temperature (\u00B0F)",
      y = "Number of Days"
    ) +
    ggplot2::theme_minimal()
}
