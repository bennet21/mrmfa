sets <- c("region", "year", "scenario", "variable")
rel <- data.frame(region = c("R1", "R1", "R1", "R2"), country = c("A", "B", "C", "D"))
years <- c(2025, 2030)
countries <- c("A", "B", "C", "D")

# region R1 has three countries with equal population, R2 consists of country D
.buildInputs <- function(regional2025, regional2030, cap, speed = 2125, relative = c(1, 1, 3)) {
  x <- new.magpie(c("R1", "R2"), years, "s.residential", fill = c(regional2025, 20, regional2030, 20), sets = sets)
  pop <- new.magpie(countries, years, "s", fill = 1, sets = sets[1:3])
  relativeFloorspace <- new.magpie(countries, years, "s.residential", fill = c(relative, 1), sets = sets)
  list(
    x = x,
    pop = pop,
    weight = pop * relativeFloorspace,
    cap = new.magpie("GLO", NULL, "s.residential", fill = cap, sets = sets),
    speed = new.magpie("GLO", NULL, "s", fill = speed, sets = sets[1:3])
  )
}

.disaggregate <- function(inputs) {
  toolDisaggregateCapped(inputs$x, rel = rel, from = "region", to = "country", weight = inputs$weight,
                         pop = inputs$pop, cap = inputs$cap, speed = inputs$speed)
}

test_that("without a cap the regional mean is distributed by weight", {
  result <- .disaggregate(.buildInputs(30, 50, NA))
  expect_equal(as.vector(result[, 2030, ]), c(30, 30, 90, 20))
})

test_that("countries above the cap are fixed and the remainder is redistributed by weight", {
  result <- .disaggregate(.buildInputs(30, 50, 60))
  # no cap in the start year
  expect_equal(as.vector(result[, 2025, ]), c(18, 18, 54, 20))
  expect_equal(as.vector(result[, 2030, ]), c(45, 45, 60, 20))
})

test_that("redistribution can push further countries to the cap", {
  result <- .disaggregate(.buildInputs(30, 50, 55, relative = c(1, 2, 3)))
  expect_equal(as.vector(result[, 2030, ]), c(40, 55, 55, 20))
})

test_that("an excess over the cap in the start year decreases linearly", {
  result <- .disaggregate(.buildInputs(50, 50, 60, speed = 2125))
  expect_equal(as.vector(result[, 2025, ]), c(30, 30, 90, 20))
  # the limit of C is 60 + 30 * (1 - 5 / 100) in 2030
  expect_equal(as.vector(result[, 2030, ]), c(30.75, 30.75, 88.5, 20))
})

test_that("the limits are scaled up where they cannot hold the regional total", {
  expect_warning(result <- .disaggregate(.buildInputs(30, 70, 60)), "scaled up")
  expect_equal(as.vector(result[, 2030, ]), c(70, 70, 70, 20))
})

test_that("a cap requires a convergence year", {
  expect_error(.disaggregate(.buildInputs(30, 50, 60, speed = NA)), "convergence year")
})
