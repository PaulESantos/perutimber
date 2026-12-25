test_that("search_perutimber returns a character vector", {
  splist <- c("Swietenia macrophylla", "Carapa guianensis", "Cedrela odorata")
  expect_type(search_perutimber(splist), "character")
})

test_that("search_perutimber returns the correct accepted names", {
  splist <- c("Swietenia macrophylla", "Carapa guianensis", "Cedrela odorata")
  expect_equal(search_perutimber(splist), c("Present", "Present", "Present"))
})

test_that("search_perutimber handles standardization, fuzzy, split genus, and unmatched", {
  splist <- c(
    "swietenia macrophylla",
    "Virola parkeri",
    "Virola excisa",
    "Welfia alfredi",
    "Foo bar",
    "Swietenia  macrophylla"
  )
  res <- search_perutimber(splist)
  expect_equal(
    res,
    c("Present", "Present", "Present", "P_updated_name", "", "Present")
  )
})

test_that("search_perutimber handles empty input and all-unmatched input", {
  expect_equal(search_perutimber(character(0)), character(0))
  expect_warning(res <- search_perutimber(c("Foo bar", "Baz qux")))
  expect_equal(res, c("", ""))
})

test_that("search_pt deduplicates queries and preserves order and attributes", {
  splist <- c("Cedrela odorata", "Welfia alfredi", "Cedrela odorata")
  res <- search_pt(splist, show_correct = TRUE)
  expect_equal(nrow(res), 3L)
  expect_equal(res$name_submitted, splist)
  expect_equal(res$Correct, c(TRUE, FALSE, TRUE))
  expect_equal(attr(res, "match_type"), c("exact", "fuzzy", "exact"))
  expect_equal(attr(res, "match_distance"), c(0, 1, 0))
})

test_that("search_pt finds split genus Virola species directly", {
  res <- search_pt(c("Virola parkeri", "Virola excisa"), show_correct = TRUE)
  expect_equal(res$input_genus, c("Virola", "Virola"))
  expect_equal(res$input_epitheton, c("parkeri", "excisa"))
  expect_equal(res$accepted_name, c("Viola diffusa", "Viola hamiltoniana"))
  expect_equal(res$Correct, c(TRUE, TRUE))
  expect_equal(attr(res, "match_type"), c("exact", "exact"))
})

test_that("classify_algo handles trailing infra rank without error", {
  cls <- .splist_classify(c("CEDRELA ODORATA VAR.", "EUTERPE PRECATORIA VAR. PRECATORIA"))
  expect_equal(nrow(cls), 2L)
  expect_equal(unname(cls[1, "Genus"]), "CEDRELA")
  expect_equal(unname(cls[1, "Epithet"]), "ODORATA")
  expect_equal(unname(cls[2, "Variety"]), "PRECATORIA")
})

test_that("fuzzy_match handles grammar_check and genus_fuzzy safely", {
  res_gf <- search_pt("Swieteni macrophylla", genus_fuzzy = TRUE, max_distance = 1)
  expect_equal(res_gf$accepted_name, "Swietenia macrophylla")

  res_gr <- search_pt("Welfia alfredi", grammar_check = TRUE, max_distance = 0)
  expect_equal(res_gr$accepted_name, "Welfia alfredii")
})

test_that("pt_fuzzy_search handles empty and mixed inputs", {
  expect_null(pt_fuzzy_search(character(0)))
  expect_warning(res <- pt_fuzzy_search(c("Welfia alfredi", "Foo bar")))
  expect_true(is.data.frame(res))
  expect_true("Welfia alfredii" %in% res$accepted_name)
})
