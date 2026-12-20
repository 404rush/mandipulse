write_export <- function(lines) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  writeLines(lines, path)
  path
}

test_that("Agmarknet exports are read into the live store's shape", {
  path <- write_export(c(
    "Daily Price Report for Onion",
    "State/UT,District,Market,Commodity,Variety,Grade,Min Price,Max Price,Modal Price,Price Unit,Price Date",
    "Maharashtra,Nashik,APMC Lasalgaon,Onion,Red,FAQ,\"1,500\",\"2,900\",\"2,400\",Rs./Quintal,02-11-2026",
    "NCT of Delhi,Delhi,Azadpur,Onion,Red,FAQ,1800,3200,2600,Rs./Quintal,02-11-2026"
  ))
  out <- mp_read_agmarknet_csv(path)
  expect_equal(nrow(out), 2)
  expect_equal(out$arrival_date[1], as.Date("2026-11-02"))
  expect_true("Lasalgaon" %in% out$market) # "APMC " prefix dropped
  expect_equal(out$modal_price[out$market == "Lasalgaon"], 2400)
})

test_that("unexpected units and wrong files are refused", {
  rs_kg <- write_export(c(
    "title",
    "State/UT,District,Market,Commodity,Variety,Grade,Min Price,Max Price,Modal Price,Price Unit,Price Date",
    "Maharashtra,Nashik,Lasalgaon,Onion,Red,FAQ,15,29,24,Rs./Kg,02-11-2026"
  ))
  expect_error(mp_read_agmarknet_csv(rs_kg), "unexpected price unit")

  other <- write_export(c("title", "a,b,c", "1,2,3"))
  expect_error(mp_read_agmarknet_csv(other), "not an Agmarknet price report")
})

test_that("an empty manual folder gives an empty tibble", {
  expect_equal(nrow(mp_read_agmarknet_dir(withr::local_tempdir())), 0)
})
