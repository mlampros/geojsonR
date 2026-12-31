
# missing values in the 'properties' of TO_GeoJson : JSON null for each type, at any depth, and all other values as before

init <- TO_GeoJson$new()

# the text of the 'properties' member. The members of a JSON object are sorted by name, so 'type' comes next

props_txt <- function(props) {
  dump <- init$Feature(list(geometry = list(Point = c(1, 2)), properties = props), stringify = TRUE)$json_dump
  sub("^.*\"properties\": (.*), \"type\": \"Feature\"}$", "\\1", dump)
}

# base R reference for the text of a named list of logical, integer, character and whole double values

ref_txt <- function(x) {

  if (is.list(x)) {
    x <- x[order(names(x), method = "radix")]
    return(paste0("{", paste0("\"", names(x), "\": ", vapply(x, ref_txt, ""), collapse = ", "), "}"))
  }

  items <- if (is.logical(x)) tolower(as.character(x)) else if (is.character(x)) paste0("\"", x, "\"") else sprintf("%.0f", x)
  items[is.na(x)] <- "null"

  if (length(x) == 1) items else paste0("[", paste(items, collapse = ", "), "]")
}


testthat::test_that("a missing value of each type is written as null", {

  testthat::expect_identical(props_txt(list(a = NA)), "{\"a\": null}")
  testthat::expect_identical(props_txt(list(a = NA_integer_)), "{\"a\": null}")
  testthat::expect_identical(props_txt(list(a = NA_character_)), "{\"a\": null}")
  testthat::expect_identical(props_txt(list(a = NA_real_)), "{\"a\": null}")
  testthat::expect_identical(props_txt(list(a = NaN)), "{\"a\": null}")

  testthat::expect_identical(props_txt(list(a = NA, b = NA_integer_, c = NA_character_, d = NA_real_)),
                             "{\"a\": null, \"b\": null, \"c\": null, \"d\": null}")
})


testthat::test_that("a missing value inside an integer vector is written as null, at any position", {

  testthat::expect_identical(props_txt(list(a = c(NA, 2L, 3L))), "{\"a\": [null, 2, 3]}")
  testthat::expect_identical(props_txt(list(a = c(1L, NA, 3L))), "{\"a\": [1, null, 3]}")
  testthat::expect_identical(props_txt(list(a = c(1L, 2L, NA))), "{\"a\": [1, 2, null]}")
  testthat::expect_identical(props_txt(list(a = c(NA_integer_, NA_integer_))), "{\"a\": [null, null]}")
  testthat::expect_identical(props_txt(list(a = c(1, NA, 3))), "{\"a\": [1, null, 3]}")
})


testthat::test_that("missing values in a nested list and in a FeatureCollection are written as null", {

  nested <- list(a = list(b = NA, c = list(d = NA_integer_, e = NA_character_, f = c(1L, NA))))
  testthat::expect_identical(props_txt(nested), "{\"a\": {\"b\": null, \"c\": {\"d\": null, \"e\": null, \"f\": [1, null]}}}")

  feat <- function(props) list(geometry = list(Point = c(1, 2)), properties = props)
  dump <- init$FeatureCollection(list(features = list(Feature = feat(list(a = NA)), Feature = feat(list(a = c(NA, 5L))))),
                                 stringify = TRUE)$json_dump
  testthat::expect_true(grepl("\"properties\": {\"a\": null}", dump, fixed = TRUE))
  testthat::expect_true(grepl("\"properties\": {\"a\": [null, 5]}", dump, fixed = TRUE))
})


testthat::test_that("values next to the missing value of their type are written as before", {

  # NA_integer_ is stored as -2147483648 : the smallest integer of R is one above it, and as a double it is a real value

  min_int <- -.Machine$integer.max
  testthat::expect_identical(props_txt(list(a = min_int, b = .Machine$integer.max)), "{\"a\": -2147483647, \"b\": 2147483647}")
  testthat::expect_identical(props_txt(list(a = c(min_int, NA, 0L, .Machine$integer.max))), "{\"a\": [-2147483647, null, 0, 2147483647]}")
  testthat::expect_identical(props_txt(list(a = -2147483648)), "{\"a\": -2147483648}")

  testthat::expect_identical(props_txt(list(a = TRUE, b = FALSE)), "{\"a\": true, \"b\": false}")
  testthat::expect_identical(props_txt(list(a = "NA", b = "", c = "null")), "{\"a\": \"NA\", \"b\": \"\", \"c\": \"null\"}")
  testthat::expect_identical(props_txt(list(a = integer(0), b = 7L, c = c(7L, 7L))), "{\"a\": [], \"b\": 7, \"c\": [7, 7]}")
})


testthat::test_that("random properties with missing values give the text of a base R reference", {

  set.seed(1)

  one_value <- function() {
    switch(sample(6, 1),
           sample(c(TRUE, FALSE, NA), 1),
           sample(c(-5:5, NA), 1),
           sample(c("x", "NA", "", NA), 1),
           as.numeric(sample(c(-5:5, NA), 1)),
           sample(c(-5:5, NA), sample(2:20, 1), replace = TRUE),
           as.numeric(sample(c(-5:5, NA), sample(2:20, 1), replace = TRUE)))
  }

  for (i in 1:200) {
    props <- lapply(1:6, function(j) one_value())
    names(props) <- sample(letters, 6)
    props$inner <- list(b = one_value(), a = one_value())
    testthat::expect_identical(props_txt(props), ref_txt(props))
  }
})


testthat::test_that("the returned list keeps the missing values of the input", {

  props <- list(a = NA, b = NA_integer_, c = NA_character_, d = c(1L, NA))
  res <- init$Feature(list(geometry = list(Point = c(1, 2)), properties = props), stringify = TRUE)
  testthat::expect_identical(res$properties, props)
})
