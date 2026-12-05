#' Graph Country Population Over Time
#'
#' Using ggplot2 and the WorldPopulation dataset, this function
#' creates a graph of national population over time.
#'
#' @param country A character string representing a country
#'   present in the WorldPopulation dataset.
#' @return A ggplot object showing national population over time.
#' @examples
#' CountryPopulation("United States of America")
#' CountryPopulation("Russian Federation")
#' @importFrom dplyr %>% filter
#' @importFrom ggplot2 ggplot aes geom_line geom_point
#' @importFrom ggplot2 scale_y_continuous labs theme_classic
#' @export
CountryPopulation <- function(country) {

  if (!(country %in% WorldPopulation$Country)) {
    stop("Country not found")
  }

  WorldPopulation |>
    dplyr::filter(Country == country) |>
    ggplot2::ggplot(ggplot2::aes(x = Year, y = Population)) +
    ggplot2::geom_line(color = "black", linewidth = 1) +
    ggplot2::geom_point(color = "black", size = 1.2) +
    ggplot2::scale_y_continuous(labels = scales::comma) +
    ggplot2::labs(
      title = country,
      x = "Year",
      y = "Population (thousands)"
    ) +
    ggplot2::theme_classic()
}
