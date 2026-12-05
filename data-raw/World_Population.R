population_raw <- read_excel(
  "data-raw/World_Population.xlsx",
  sheet = "ESTIMATES",
  skip = 16
)

# Keep only actual countries/areas. The regular expression in matches()
# selects the population estimate columns from 1950 through 2020.
WorldPopulation <- population_raw %>%
  filter(Type == "Country/Area") %>%
  select(
    Country = matches("^Region, subregion, country or area"),
    matches("^(19[5-9][0-9]|20(0[0-9]|1[0-9]|20))$")
  ) %>%
  mutate(
    Country = str_squish(Country)
  ) %>%
  pivot_longer(
    cols = -Country,
    names_to = "Year",
    values_to = "Population"
  ) %>%
  mutate(
    Year = as.numeric(Year),
    Population = as.numeric(Population)
  )
