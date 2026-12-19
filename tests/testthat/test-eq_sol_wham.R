test_that("eq_sol_wham() matches eq_sol_fixed() when mass_ha == 0", {
  pb1 <- eq_sol_fixed(8, 50, 0,  "Cerussite", element = "Pb")
  pb2 <- eq_sol_wham(8, 50, 0,  "Cerussite", element = "Pb")
  expect_equal(pb1, pb2)
})

test_that("eq_sol_wham() forwards temp to PHREEQC input", {
  inp <- eq_sol_wham(8, 50, 0, "Cerussite", element = "Pb", temp = 10, print = "input")
  expect_true(any(grepl("temp\\s+10", inp)))
})

test_that("eq_sol_wham() iterates when actual mu is below initial mu_is", {
  pb_high_init <- eq_sol_wham(
    element = "Pb", ph = 7.5, dic = 5, phase = "Cerussite",
    mass_ha = 3.5e-3, mu_is = 0.003, max_iter = 5
  )
  pb_low_init <- eq_sol_wham(
    element = "Pb", ph = 7.5, dic = 5, phase = "Cerussite",
    mass_ha = 3.5e-3, mu_is = 0.0005, max_iter = 5
  )
  expect_lt(pb_high_init$mu, 0.003)
  expect_equal(pb_high_init$pb_ppb, pb_low_init$pb_ppb, tolerance = 1e-3)
})
