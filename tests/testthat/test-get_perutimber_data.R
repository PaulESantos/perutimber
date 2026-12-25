test_that("it returns the correct output", {
  splist <- c(
    "Euterpe precatoria var. precatorio",
    "Welfia alfredi",
    "Hibiscus abelmoschus var. betulifolius"
  )

  expected <- data.frame(
    names_submitted = c(
      "Euterpe precatoria var. precatorio",
      "Welfia alfredi"
    ),
    accepted_name = c(
      "Euterpe precatoria var. precatoria",
      "Welfia alfredii"
    ),
    accepted_name_author = c("", "A.J. Hend. & Villalba"),
    accepted_family = c("Arecaceae", "Arecaceae"),
    common_name = c("Huasaí, Saké, Tsáke", "Camona"),
    accepted_name_rank = c("variety", "species"),
    habit = c("Palma arbórea", "Palma arbórea"),
    plant_height_m = c("8-18(-25) m.", "10-20(-25) m."),
    regions = c("AM, LO, MD, PA, SM.", "PA."),
    elevation_m = c("100-1000(-2000)", "1400-1700"),
    uses = c("madera aserrada", "con aptitud maderable"),
    stringsAsFactors = FALSE
  )

  result <- get_perutimber_data(splist)

  expect_equal(result, expected)
})

test_that("get_perutimber_data handles duplicated, missing, empty, and unmatched entries", {
  res_dup <- get_perutimber_data(c("Guarea kunthiana", "Ocotea aciphylla"))
  expect_equal(nrow(res_dup), 2L)
  expect_equal(res_dup$accepted_name, c("Guarea kunthiana", "Ocotea aciphylla"))

  res_fixed <- get_perutimber_data(c(
    "Tachigali inca",
    "Tachigali rodolfo-rocioii",
    "Ocotea oblonga subsp. oblonga",
    "Virola cumala"
  ))
  expect_equal(nrow(res_fixed), 4L)
  expect_equal(res_fixed$accepted_name, c(
    "Tachigali inca",
    "Tachigali rodolfo-rocioii",
    "Ocotea oblonga subsp. oblonga",
    "Virola cumala"
  ))
  expect_false(any(is.na(res_fixed$accepted_family)))

  expect_warning(res_none <- get_perutimber_data("Foo bar"))
  expect_equal(nrow(res_none), 0L)

  res_empty <- get_perutimber_data(character(0))
  expect_equal(nrow(res_empty), 0L)
})

test_that("perutimber_data has 1-to-1 unique accepted_name integrity with tab_perutimber", {
  pt_data <- perutimber::perutimber_data
  tab_pt <- perutimber::tab_perutimber
  expect_equal(sum(duplicated(pt_data$accepted_name)), 0L)
  expect_equal(sum(is.na(pt_data$accepted_name) | pt_data$accepted_name == ""), 0L)
  expect_setequal(pt_data$accepted_name, unique(tab_pt$accepted_name))
})
