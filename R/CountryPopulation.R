#' Graph Country Population Over Time
#'
#' Using ggplot and the WorldPopulation dataset, this function
#' creates a graph of national population over time.
#'
#'
#' @param country A contry with data in the WorldPopulation Dataset
#' @return A graph national population over time
#' @examples
#' CountryPopulation("United States of America")
#' CountryPopulation("Russian Federation")
#' @export
CountryPopulation <- function(country) {
  if (!(country %in% WorldPopulation$Country)) {
    stop("Country not found")
  }

  WorldPopulation %>%
    filter(Country == country) %>%
    ggplot(aes(x = Year, y = Population)) +
    geom_line(color = "black", linewidth = 1) +
    geom_point(color = "black", size = 1.2) +
    scale_y_continuous(labels = scales::comma) +
    labs(
      title = country,
      x = "Year",
      y = "Population (thousands)"
    ) +
    theme_classic()
}
