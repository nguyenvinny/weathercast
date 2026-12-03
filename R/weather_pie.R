#' Create a Weather Conditions Pie Chart
#'
#' Displays the proportion of different weather conditions.
#'
#' @param data Weather data returned by get_weather().
#'
#' @return A ggplot2 pie chart.
#'
#' @examples
#' \dontrun{
#' weather <- get_weather("Gainesville, Florida")
#' weather_pie(weather)
#' }
#'
#' @export

weather_pie <- function(data) {

  weather_data <- clean_weather(data)

  # Count weather conditions
  condition_data <- dplyr::count(
    weather_data,
    weather_condition
  )

  # Calculate percentages
  condition_data$percentage <-
    condition_data$n / sum(condition_data$n) * 100

  # Create pie chart
  ggplot2::ggplot(
    condition_data,
    ggplot2::aes(
      x = "",
      y = n,
      fill = weather_condition
    )
  ) +
    ggplot2::geom_col(width = 1) +
    ggplot2::coord_polar(theta = "y") +
    ggplot2::labs(
      title = "Weather Conditions Distribution",
      fill = "Weather Condition"
    ) +
    ggplot2::theme_void()
}
