test_that("Invalid country names produce an error", {
  expect_error(CountryPopulation("FakeCountry"),
               "Country not found")
})
