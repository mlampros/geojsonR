# the output of save_R_list_Features_2_FeatureCollection : nesting, strings, missing values, names and the output file

save_lst <- function(...) save_R_list_Features_2_FeatureCollection(list(...))

sq <- function(k = 0) matrix(c(0, 1, 1, 0, 0, 0, 1, 0) + k, 4, 2)

feat <- function(coords, type = "Polygon", props = list(a = 1L), id = 1L) {
  list(type = "Feature", id = id, properties = props, geometry = list(type = type, coordinates = coords))
}

read_coords <- function(txt, i = 1) FROM_GeoJson(txt)$features[[i]]$geometry$coordinates

read_props <- function(txt) FROM_GeoJson(txt)$features[[1]]$properties

# base R reference for the written nesting : the text of the coordinates of the only feature, evaluated by R with
# "[" as 'list('. It does not use the reader of the package

nested <- function(txt) {
  arr <- regmatches(txt, regexpr("\"coordinates\":[][0-9., -]*", txt))
  arr <- sub("\"coordinates\":", "", arr, fixed = TRUE)
  eval(parse(text = gsub("]", ")", gsub("[", "list(", arr, fixed = TRUE), fixed = TRUE)))
}

ring_ref <- function(m) lapply(seq_len(nrow(m)), function(r) list(m[r, 1], m[r, 2]))

polygon_ref <- function(p) if (is.matrix(p)) list(ring_ref(p)) else lapply(p, ring_ref)       # 3 levels (RFC 7946, 3.1.6)

multipolygon_ref <- function(x) lapply(x, polygon_ref)                                        # 4 levels (RFC 7946, 3.1.7)


testthat::test_that("each polygon of a MultiPolygon is written, with its own holes", {

  k <- list(list(sq(0), sq(0.5)), list(sq(10), sq(10.5)))
  txt <- save_lst(feat(k, "MultiPolygon"))
  testthat::expect_equal(nested(txt), multipolygon_ref(k))
  testthat::expect_equal(read_coords(txt), k)

  k <- list(sq(0), list(sq(10), sq(10.5)), sq(20), list(sq(30), sq(30.25), sq(30.5)))
  txt <- save_lst(feat(k, "MultiPolygon"))
  testthat::expect_equal(nested(txt), multipolygon_ref(k))
  testthat::expect_equal(read_coords(txt), k)
})


testthat::test_that("a Polygon is written with 3 levels in each of its forms", {

  for (type in c("Polygon", "POLYGON")) {
    testthat::expect_equal(nested(save_lst(feat(sq(), type))), polygon_ref(sq()))
    testthat::expect_equal(nested(save_lst(feat(list(sq()), type))), polygon_ref(sq()))
    testthat::expect_equal(nested(save_lst(feat(list(list(sq())), type))), polygon_ref(sq()))
    for (n in 2:4) {
      rings <- lapply(seq_len(n), sq)
      testthat::expect_equal(nested(save_lst(feat(rings, type))), polygon_ref(rings))
      testthat::expect_equal(nested(save_lst(feat(list(rings), type))), polygon_ref(rings))
    }
  }
})


testthat::test_that("a MultiPolygon is written with 4 levels for 1, 2 and 3 polygons", {

  for (type in c("MultiPolygon", "MULTIPOLYGON")) {
    for (n in 1:3) {
      plain <- lapply(seq_len(n), sq)
      holes <- lapply(seq_len(n), function(k) list(sq(k), sq(k + 0.5)))
      testthat::expect_equal(nested(save_lst(feat(plain, type))), multipolygon_ref(plain))
      testthat::expect_equal(nested(save_lst(feat(holes, type))), multipolygon_ref(holes))
    }
    testthat::expect_equal(nested(save_lst(feat(sq(), type))), multipolygon_ref(list(sq())))
  }
})


testthat::test_that("the nesting does not depend on the order of 'type' and 'coordinates'", {

  shapes <- list(feat(list(sq(0), sq(0.5)), "Polygon"),
                 feat(list(list(sq(0), sq(0.5))), "MultiPolygon"),
                 feat(sq(), "MultiPolygon"))

  for (f in shapes) {
    r <- f
    r$geometry <- r$geometry[c("coordinates", "type")]
    testthat::expect_identical(save_lst(r), save_lst(f))
  }
})


testthat::test_that("random polygons and multipolygons are read back as they were (reference: the input)", {

  set.seed(1)
  rand_ring <- function() matrix(sample(-720:720, 2 * sample(1:6, 1), replace = TRUE) / 4, ncol = 2)
  rand_poly <- function() {
    n <- sample(1:3, 1)
    if (n == 1) rand_ring() else replicate(n, rand_ring(), simplify = FALSE)
  }

  for (r in 1:50) {
    m <- replicate(sample(1:4, 1), rand_poly(), simplify = FALSE)
    p <- rand_poly()
    txt_m <- save_lst(feat(m, "MultiPolygon"))
    txt_p <- save_lst(feat(p, "Polygon"))
    testthat::expect_equal(nested(txt_m), multipolygon_ref(m))
    testthat::expect_equal(nested(txt_p), polygon_ref(p))
    testthat::expect_equal(read_coords(txt_m), m)
    testthat::expect_equal(read_coords(txt_p), if (is.matrix(p)) p else list(p))      # the reader returns list(list(outer, hole))
  }
})


testthat::test_that("lists of coordinates that are not a Polygon or a MultiPolygon give an error", {

  testthat::expect_error(save_lst(feat(list(list(sq(0)), list(sq(1))), "Polygon")), "numeric matrix")
  testthat::expect_error(save_lst(feat(list(sq(0), list(sq(1))), "Polygon")), "numeric matrix")
  testthat::expect_error(save_lst(feat(list(list(list(sq(0)))), "MultiPolygon")), "numeric matrix")

  for (type in c("Polygon", "MultiPolygon")) {
    testthat::expect_error(save_lst(feat(list(), type)), "empty")
    testthat::expect_error(save_lst(feat(list(sq(), matrix(0, 0, 2)), type)), "empty")
    testthat::expect_error(save_lst(feat(list(matrix(0, 3, 3), sq()), type)), "2 columns")
  }
})


testthat::test_that("strings, property names and the id are escaped and read back as they were", {

  ascii <- intToUtf8(1:127)
  strings <- c("", "plain", 'say "hi"', "C:\\new", "\\", "\"", "line\nbreak\ttab\r", "a/b", '", "z": 1, "y": "', ascii)

  for (s in strings) {
    txt <- save_lst(feat(sq(), props = list(a = s, b = 2L), id = s))
    y <- FROM_GeoJson(txt)$features[[1]]
    testthat::expect_identical(y$properties$a, s)
    testthat::expect_identical(names(y$properties), c("a", "b"))
    testthat::expect_identical(y$id, s)
  }

  for (s in strings[-1]) {
    for (value in list("text", 2.5, 3L)) {
      y <- read_props(save_lst(feat(sq(), props = stats::setNames(list(value), s))))
      testthat::expect_identical(names(y), s)
      testthat::expect_equal(y[[1]], value)
    }
  }
})


testthat::test_that("strings that need no escaping give the same text as before, and the input is not changed", {

  props <- list(a = "caf\u00e9 / 'x'", 'b"' = 2L)
  f <- feat(sq(), props = props["a"], id = "id_1")
  testthat::expect_true(grepl("\"id\":\"id_1\", \"properties\":{\"a\":\"caf\u00e9 / 'x'\"}", save_lst(f), fixed = TRUE,
                               useBytes = TRUE))

  f <- feat(sq(), props = props)
  invisible(save_lst(f))
  testthat::expect_identical(names(props), c("a", 'b"'))
  testthat::expect_identical(names(f$properties), c("a", 'b"'))
})


testthat::test_that("a missing or non-finite property or id gives an error with the feature and the property", {

  for (bad in list(NA_real_, NaN, Inf, -Inf, NA_integer_, NA_character_)) {
    f <- feat(sq(), props = list(fine = 1, prop_bad = bad))
    testthat::expect_error(save_lst(feat(sq()), f), "Sublist:2 .*'prop_bad'")
  }

  for (bad in list(NA_integer_, NA_character_)) {
    testthat::expect_error(save_lst(feat(sq()), feat(sq(), id = bad)), "'id'.*Sublist:2")
  }

  testthat::expect_error(save_lst(feat(sq(), props = list(a = NA))))
})


testthat::test_that("the largest and smallest finite values and the text 'NA' are not missing", {

  y <- read_props(save_lst(feat(sq(), props = list(a = "NA", b = .Machine$integer.max, c = -.Machine$integer.max,
                                                   d = 0, e = 2^100, f = -2^100), id = "NA")))
  testthat::expect_identical(y$a, "NA")
  testthat::expect_equal(y$b, .Machine$integer.max)
  testthat::expect_equal(y$c, -.Machine$integer.max)
  testthat::expect_equal(y$d, 0)
  testthat::expect_equal(y$e, 2^100)
  testthat::expect_equal(y$f, -2^100)
})


testthat::test_that("a missing or non-finite coordinate gives an error in every form and position", {

  for (bad in list(NA_real_, NaN, Inf, -Inf)) {
    for (pos in c(1, 4, 5, 8)) {                                   # first and last row of each column
      m <- sq()
      m[pos] <- bad
      forms <- list(feat(m), feat(list(m)), feat(list(sq(), m)), feat(list(list(sq(), m))),
                    feat(m, "MultiPolygon"), feat(list(sq(), m), "MultiPolygon"),
                    feat(list(sq(), list(sq(), m)), "MultiPolygon"))
      for (f in forms) testthat::expect_error(save_lst(feat(sq()), f), "coordinates.*Sublist:2")
    }
  }

  m <- matrix(c(0L, 1L, NA, 0L, 0L, 1L), 3, 2)                     # an integer matrix as a ring
  testthat::expect_error(save_lst(feat(list(list(m)))), "coordinates.*Sublist:1")
})


testthat::test_that("a feature needs exactly the names 'type', 'id', 'properties' and 'geometry'", {

  msg <- "must include the following names"
  f <- feat(sq())

  for (n in 1:3) {
    for (keep in utils::combn(names(f), n, simplify = FALSE)) testthat::expect_error(save_lst(f[keep]), msg)
  }

  for (extra in c("aaa", "url", "zzz", "type")) {
    testthat::expect_error(save_lst(c(f, stats::setNames(list("Feature"), extra))), msg)
  }

  testthat::expect_error(save_lst(stats::setNames(f, c("type", "id", "properties", "type"))), msg)
  testthat::expect_error(save_lst(unname(f)), msg)
  testthat::expect_error(save_lst(list()), msg)

  for (ord in list(1:4, 4:1, c(2, 4, 1, 3))) testthat::expect_identical(save_lst(f[ord]), save_lst(f))
})


testthat::test_that("an output file that cannot be written gives an error with its path", {

  no_dir <- file.path(tempfile("no_such_dir"), "x.geojson")
  testthat::expect_error(save_R_list_Features_2_FeatureCollection(list(feat(sq())), path_to_file = no_dir),
                         "x.geojson", fixed = TRUE)

  dir_in <- tempfile("merge_in")
  dir.create(dir_in)
  on.exit(unlink(dir_in, recursive = TRUE))
  writeLines("{}", file.path(dir_in, "a.json"))
  testthat::expect_error(merge_files(paste0(dir_in, "/"), no_dir), "x.geojson", fixed = TRUE)

  # a device that can be opened, but is always full
  testthat::skip_if_not(file.exists("/dev/full"))
  testthat::expect_error(save_R_list_Features_2_FeatureCollection(list(feat(sq())), path_to_file = "/dev/full"), "/dev/full")
  testthat::expect_error(suppressWarnings(merge_files(paste0(dir_in, "/"), "/dev/full")), "/dev/full")
})


testthat::test_that("a valid output file has the returned text, and an invalid input leaves the file as it was", {

  path <- tempfile(fileext = ".geojson")
  dir_in <- tempfile("merge_in")
  on.exit(unlink(c(path, dir_in), recursive = TRUE))

  txt <- save_R_list_Features_2_FeatureCollection(list(feat(sq()), feat(sq(1))), path_to_file = path)
  testthat::expect_identical(paste(readLines(path, warn = FALSE), collapse = "\n"), txt)

  testthat::expect_error(save_R_list_Features_2_FeatureCollection(list(feat(sq(), props = list(a = NA_real_))), path_to_file = path))
  testthat::expect_identical(paste(readLines(path, warn = FALSE), collapse = "\n"), txt)

  dir.create(dir_in)
  cat("first", file = file.path(dir_in, "a.json"))
  cat("second", file = file.path(dir_in, "b.json"))
  out <- tempfile(fileext = ".json")
  on.exit(unlink(out), add = TRUE)
  merge_files(paste0(dir_in, "/"), out)
  testthat::expect_identical(readLines(out, warn = FALSE), c("first", "second"))
})
