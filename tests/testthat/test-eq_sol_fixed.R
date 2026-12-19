
test_that("Hydrocerussite solubility minimum is ~ 68 ppb", {
  expect_equal(round(eq_sol_fixed(9.8, 3.7, 0,  "Hydcerussite", element = "Pb")$pb_ppb), 68)
})

test_that("eq_sol_fixed() forwards temp to PHREEQC input", {
  inp <- eq_sol_fixed(9.8, 3.7, 0, "Hydcerussite", element = "Pb", temp = 12, print = "input")
  expect_true(any(grepl("temp\\s+12", inp)))
})
