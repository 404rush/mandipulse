# Placing markets at district points, and distances.

test_that("district names match exactly, by rename, by name and by spelling", {
  m <- data.frame(
    state = c("Uttar Pradesh", "Karnataka", "Telangana", "Maharashtra", "Uttar Pradesh",
              "Gujarat", "Nowhere"),
    district = c("Agra", "Bengaluru", "Sangareddy", "Sholapur", "Kasganj", "Morbi", "Atlantis"),
    market = letters[1:7]
  )
  x <- mp_locate_markets(m)
  expect_equal(x$located, c("exact", "alias", "alias", "close", "alias", "alias", NA))
  pts <- mp_district_points()
  at <- function(st, d) unlist(pts[pts$state == st & pts$district == d, c("lat", "lon")])
  expect_equal(unname(unlist(x[1, c("lat", "lon")])), unname(at("Uttar Pradesh", "Agra")))
  expect_equal(unname(unlist(x[2, c("lat", "lon")])), unname(at("Karnataka", "Bangalore")))
  # Sangareddy is in old Medak, not Rangareddy, despite the closer spelling.
  expect_equal(unname(unlist(x[3, c("lat", "lon")])), unname(at("Andhra Pradesh", "Medak")))
  expect_equal(unname(unlist(x[4, c("lat", "lon")])), unname(at("Maharashtra", "Solapur")))
  expect_true(all(is.na(x[7, c("lat", "lon")])))
})

test_that("every alias points to a real 2011 district", {
  ali <- utils::read.csv(system.file("extdata", "district_aliases.csv", package = "mandipulse"))
  pts <- mp_district_points()
  expect_true(all(ali$to %in% mandipulse:::norm_letters(pts$district)))
  expect_false(any(duplicated(ali$from)))
  expect_equal(nrow(pts), 641)
  expect_true(all(pts$lat > 6 & pts$lat < 38 & pts$lon > 68 & pts$lon < 98))
})

test_that("distances are great-circle kilometres", {
  # Delhi (Azadpur) to Lasalgaon: about 1,000 km in a straight line.
  d <- mp_distance_km(28.708, 77.176, 20.15, 74.233)
  expect_gt(d, 950)
  expect_lt(d, 1050)
  expect_equal(mp_distance_km(20, 74, 20, 74), 0)
  expect_equal(mp_distance_km(0, 0, 0, 1), 111.19, tolerance = 0.01)
})
