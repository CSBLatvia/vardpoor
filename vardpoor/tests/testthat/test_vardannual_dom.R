# Check if the standard errors by domain do not depend on the number of domains

# require(testthat)
# devtools::load_all(path = "vardpoor")

test_vardannual_data <- function(n = 100) {

  # Independent simple random samples for 4 quarters of 2 years
  dat <- CJ(year = 2020:2021, quarter = 1:4, i = 1:n)
  dat[, id := paste(year, quarter, i, sep = "_")]
  dat[, country := "LV"]
  dat[, strata := "S1"]
  dat[, w := 10]
  dat[, dom := c("A", "B", "C")[i %% 3 + 1]]
  dat[, y := as.integer((i * 7 + quarter * 3 + year) %% 5 == 0)]
  dat[]
}

test_vardannual <- function(dat, Y, Dom, ...) {
  suppressWarnings(vardannual(Y = Y, H = "strata", PSU = "id", w_final = "w",
                              ID_level1 = "id", ID_level2 = "id", Dom = Dom,
                              country = "country", years = "year",
                              subperiods = "quarter", dataset = dat,
                              ...))$annual_results
}

test_that("Annual standard errors by domain agree with the closed form", {
  dat <- test_vardannual_data()
  res <- test_vardannual(dat, "y", "dom", method = "cros")

  # Variance of the total for each quarter: n * var(w * y), annual average of 4
  ref <- dat[, .(id, dom, z = w * y), by = .(year, quarter)]
  ref <- rbindlist(lapply(c("A", "B", "C"), function(d) {
    ref[, .(v = .N * var(z * (dom == d))), by = .(year, quarter)][
      , .(dom = d, se = sqrt(sum(v)) / 4), by = year]
  }))

  res[, year := as.integer(as.character(year))]
  setorder(res, year, dom)
  setorder(ref, year, dom)
  expect_equal(res$se, ref$se)
})

test_that("Standard errors of net changes by domain agree with the closed form", {
  dat <- test_vardannual_data()
  # Same units in both years, to have a covariance between the years
  dat[, id := paste(quarter, i, sep = "_")]

  res <- test_vardannual(dat, "y", "dom", method = "netchanges",
                         year1 = 2020, year2 = 2021)

  # Variance of the total of the differences between the years for each quarter
  dif <- dcast(dat, quarter + id + dom ~ year, value.var = "y")
  dif[, z := 10 * (`2021` - `2020`)]
  for (d in c("A", "B", "C")) {
    v <- dif[, .(v = .N * var(z * (dom == d))), by = quarter]
    expect_equal(res[dom == d, se], sqrt(sum(v$v)) / 4)
  }
})
