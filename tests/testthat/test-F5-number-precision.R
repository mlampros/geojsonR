# the numbers that save_R_list_Features_2_FeatureCollection writes must be read back as the same numbers

save_feat <- function(coords, type = "Polygon", props = list(a = 1L), ...) {
  save_R_list_Features_2_FeatureCollection(list(list(type = "Feature", id = 1L, properties = props,
                                                     geometry = list(type = type, coordinates = coords))), ...)
}

sq <- function(k = 0) matrix(c(0, 1, 1, 0, 0, 0, 1, 0) + k, 4, 2)

read_props <- function(txt) FROM_GeoJson(txt)$features[[1]]$properties

read_coords <- function(txt) FROM_GeoJson(txt)$features[[1]]$geometry$coordinates

# base R references, without the reader of the package : the written text of property 'a' (the only one), and all
# numbers of the coordinates in the order in which they are written

prop_text <- function(txt) sub(".*\"a\":([^},]*)}.*", "\\1", txt)

coord_numbers <- function(txt) {
  arr <- sub("\"coordinates\":", "", regmatches(txt, regexpr("\"coordinates\":[][0-9.,e+ -]*", txt)), fixed = TRUE)
  as.numeric(strsplit(gsub("[][ ]", "", arr), ",", fixed = TRUE)[[1]])
}

written <- function(...) unlist(lapply(list(...), function(m) as.vector(t(m))))

# equality of doubles without a tolerance

expect_same <- function(x, y) testthat::expect_identical(as.vector(x), as.vector(y))


testthat::test_that("a property that needs more than 6 decimals is read back as the same number", {

  values <- c(1.23e-8, pi, 1 / 3, 0.1 + 0.2, 23.7275123456789, 123456.123456789, 1e-300, 1 + .Machine$double.eps)

  for (v in c(values, -values)) {
    txt <- save_feat(sq(), props = list(a = v))
    testthat::expect_identical(read_props(txt)$a, v)
    testthat::expect_equal(as.numeric(prop_text(txt)), v, tolerance = 1e-14)
  }
})


testthat::test_that("numbers around the limit of 6 decimals are read back as the same number", {

  for (v in c(4e-7, 5e-7, 6e-7, 1e-6, 1.4e-6, 1.5e-6, 0.123456, 0.1234564, 0.1234565, 0.1234567, 0.9999994, 0.9999996)) {
    testthat::expect_identical(read_props(save_feat(sq(), props = list(a = v)))$a, v)
    testthat::expect_identical(read_props(save_feat(sq(), props = list(a = -v)))$a, -v)
  }
})


testthat::test_that("the smallest and the largest numbers are read back as the same number", {

  for (v in c(0, 2^-1074, .Machine$double.xmin, .Machine$double.eps, 2^53 - 1, 2^53, 2^53 + 2, 1e15, 1e22, 2^100,
              .Machine$double.xmax)) {
    testthat::expect_identical(read_props(save_feat(sq(), props = list(a = v)))$a, v)
    testthat::expect_identical(read_props(save_feat(sq(), props = list(a = -v)))$a, -v)
  }
})


testthat::test_that("a number with up to 6 decimals gives the same text as before", {

  # reference : the format with 6 decimals
  for (v in c(0, 1, -1, 1.0234, 6.0987, -0.5, 0.000001, 123456.654321, 1e10)) {
    testthat::expect_identical(prop_text(save_feat(sq(), props = list(a = v))), sprintf("%.6f", v))
  }

  testthat::expect_identical(prop_text(save_feat(sq(), props = list(a = 3L))), "3")
  testthat::expect_true(grepl("[[[0.000000,0.000000],[1.000000,0.000000],[1.000000,1.000000],[0.000000,0.000000]]]",
                              save_feat(sq()), fixed = TRUE))
})


testthat::test_that("numbers that need 15, 16 and 17 digits are written with no more digits than needed", {

  testthat::expect_identical(prop_text(save_feat(sq(), props = list(a = 23.7275123456789))), "23.7275123456789")
  testthat::expect_identical(prop_text(save_feat(sq(), props = list(a = pi))), "3.141592653589793")
  testthat::expect_identical(prop_text(save_feat(sq(), props = list(a = 0.1 + 0.2))), "0.30000000000000004")
})


testthat::test_that("the coordinates are read back as the same numbers in each form of a geometry", {

  set.seed(1)
  ring <- function(n) cbind(runif(n, -180, 180), runif(n, -90, 90))

  for (n in c(1, 2, 4, 25)) {
    a <- ring(n)
    b <- ring(n)
    d <- ring(n)

    txt <- save_feat(a)                                                         # a single matrix
    expect_same(read_coords(txt), a)
    testthat::expect_equal(coord_numbers(txt), written(a), tolerance = 1e-14)

    txt <- save_feat(list(list(a, b)))                                          # a polygon with a hole
    testthat::expect_identical(unlist(read_coords(txt)), c(a, b))
    testthat::expect_equal(coord_numbers(txt), written(a, b), tolerance = 1e-14)

    txt <- save_feat(list(a, b), "MultiPolygon")
    testthat::expect_identical(unlist(read_coords(txt)), c(a, b))
    testthat::expect_equal(coord_numbers(txt), written(a, b), tolerance = 1e-14)

    txt <- save_feat(list(list(a, b), d), "MultiPolygon")
    testthat::expect_identical(unlist(read_coords(txt)), c(a, b, d))
    testthat::expect_equal(coord_numbers(txt), written(a, b, d), tolerance = 1e-14)
  }
})


testthat::test_that("random numbers of all magnitudes are read back as the same numbers (reference: the input)", {

  set.seed(1)
  x <- c(runif(1000, -1, 1) * 10^runif(1000, -300, 300), runif(1000, -180, 180), round(runif(500, -180, 180), 7),
         round(runif(500, -180, 180), 6))
  m <- matrix(x, ncol = 2)
  txt <- save_feat(m)
  expect_same(read_coords(txt), m)

  # the reference of base R only for numbers of an ordinary size : 'as.numeric' is not exact for very small or very
  # large numbers if R has no extended precision ( as on a Mac with Apple Silicon, or with valgrind )
  ordinary <- abs(written(m)) > 1e-5 & abs(written(m)) < 1e5
  testthat::expect_gt(sum(ordinary), 2000)
  testthat::expect_equal((coord_numbers(txt) / written(m))[ordinary], rep(1, sum(ordinary)), tolerance = 1e-14)

  props <- stats::setNames(as.list(x), paste0("p", seq_along(x)))
  y <- read_props(save_feat(sq(), props = props))
  testthat::expect_identical(unlist(y[names(props)]), unlist(props))
})


testthat::test_that("the output file has the same numbers, and a second save gives the same text", {

  path <- tempfile(fileext = ".geojson")
  on.exit(unlink(path))

  m <- sq(1 / 3)
  txt <- save_feat(m, props = list(a = 1.23e-8), path_to_file = path)
  y <- FROM_GeoJson(path)$features[[1]]
  testthat::expect_identical(y$properties$a, 1.23e-8)
  expect_same(y$geometry$coordinates, m)
  testthat::expect_identical(save_feat(y$geometry$coordinates, props = y$properties), txt)
})
