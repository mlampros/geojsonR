# positions (coordinate arrays) with more or fewer than 2 numbers

# GeoJson text of a geometry; 'n' is how many numbers each position has. The first two are the longitude and the
# latitude, the further ones are -999 so that a wrong read shows up in the values and in the averages

pos_txt <- function(xy, n) {
  num <- c(xy, rep(-999, 10))[seq_len(n)]
  paste0("[", paste(format(num, digits = 15, trim = TRUE), collapse = ","), "]")
}

arr <- function(x) paste0("[", paste(x, collapse = ","), "]")

ring_txt <- function(m, n) arr(apply(m, 1, pos_txt, n = n))

ring_a <- rbind(c(0, 0), c(4, 0), c(4, 4), c(0, 4), c(0, 0))
ring_b <- rbind(c(1, 1), c(2, 1), c(2, 2), c(1, 1))
ring_c <- rbind(c(10.5, -20.25), c(11, -20), c(12, -21), c(10.5, -20.25))

# the coordinates of each branch of the reader : the text and the matrices it has to give

geoms <- list(
  LineString = list(type = "LineString", txt = function(n) ring_txt(ring_c, n), mats = ring_c),
  MultiPoint = list(type = "MultiPoint", txt = function(n) ring_txt(ring_a, n), mats = ring_a),
  Polygon = list(type = "Polygon", txt = function(n) arr(ring_txt(ring_a, n)), mats = ring_a),
  Polygon_hole = list(type = "Polygon", txt = function(n) arr(c(ring_txt(ring_a, n), ring_txt(ring_b, n))),
                      mats = list(list(ring_a, ring_b))),
  MultiLineString = list(type = "MultiLineString", txt = function(n) arr(c(ring_txt(ring_a, n), ring_txt(ring_c, n))),
                         mats = list(list(ring_a, ring_c))),
  MultiPolygon = list(type = "MultiPolygon",
                      txt = function(n) arr(c(arr(ring_txt(ring_c, n)), arr(c(ring_txt(ring_a, n), ring_txt(ring_b, n))))),
                      mats = list(ring_c, list(ring_a, ring_b))))

geom_json <- function(g, n) paste0('{"type":"', g$type, '","coordinates":', g$txt(n), '}')

# a matrix as the list of its rows (the To_List = TRUE form), at any depth

as_rows <- function(x) if (is.matrix(x)) lapply(seq_len(nrow(x)), function(i) x[i, ]) else lapply(x, as_rows)


testthat::test_that("positions with exactly 2 numbers are read as they are", {

  for (nam in names(geoms)) {
    g <- geoms[[nam]]
    js <- geom_json(g, 2)
    testthat::expect_equal(FROM_GeoJson(js)$coordinates, g$mats, info = nam)
    testthat::expect_equal(FROM_GeoJson(js, To_List = TRUE)$coordinates, as_rows(g$mats), info = nam)
  }
})


testthat::test_that("numbers after the first 2 of a position are ignored (matrix form)", {

  for (nam in names(geoms)) {
    g <- geoms[[nam]]
    for (n in c(3, 4, 7)) {
      js <- geom_json(g, n)
      testthat::expect_equal(FROM_GeoJson(js)$coordinates, g$mats, info = paste(nam, n))
      testthat::expect_equal(FROM_GeoJson_Schema(js)$coordinates, g$mats, info = paste(nam, n))
    }
  }
})


testthat::test_that("a position with fewer than 2 numbers still gives an error in the matrix form", {

  for (nam in names(geoms)) {
    for (n in 0:1) {
      testthat::expect_error(FROM_GeoJson(geom_json(geoms[[nam]], n)), info = paste(nam, n))
    }
  }
})


testthat::test_that("positions of different lengths can be mixed in one geometry", {

  js <- '{"type":"LineString","coordinates":[[1,2],[3,4,5],[6,7,8,9]]}'
  mat <- rbind(c(1, 2), c(3, 4), c(6, 7))
  testthat::expect_equal(FROM_GeoJson(js)$coordinates, mat)
  testthat::expect_equal(FROM_GeoJson(js, To_List = TRUE)$coordinates, as_rows(mat))
})


testthat::test_that("an altitude does not change the average coordinates", {

  for (nam in names(geoms)) {
    g <- geoms[[nam]]
    ref <- FROM_GeoJson(geom_json(g, 2), Average_Coordinates = TRUE)$leaflet_view_coords
    res <- FROM_GeoJson(geom_json(g, 3), Average_Coordinates = TRUE)$leaflet_view_coords
    testthat::expect_equal(res, ref, info = nam)
  }

  res <- FROM_GeoJson(geom_json(geoms$LineString, 3), Average_Coordinates = TRUE)
  testthat::expect_equal(as.vector(res$leaflet_view_coords), colMeans(ring_c))
})


testthat::test_that("an altitude is ignored inside a Feature, a FeatureCollection, a GeometryCollection and a named geometry", {

  geom <- geom_json(geoms$Polygon, 3)
  feat <- paste0('{"type":"Feature","id":1,"properties":{"a":1},"geometry":', geom, '}')
  pnt <- '{"type":"Point","coordinates":[5,6,7]}'

  testthat::expect_equal(FROM_GeoJson(feat)$geometry$coordinates, ring_a)
  testthat::expect_equal(FROM_GeoJson_Schema(feat)$geometry$coordinates, ring_a)

  fcol <- FROM_GeoJson(paste0('{"type":"FeatureCollection","features":[', feat, ',', feat, ']}'))
  testthat::expect_equal(fcol$features[[2]]$geometry$coordinates, ring_a)

  gcol <- FROM_GeoJson(paste0('{"type":"GeometryCollection","geometries":[', pnt, ',', geom, ']}'))
  testthat::expect_equal(gcol$geometries[[1]]$coordinates, c(5, 6))
  testthat::expect_equal(gcol$geometries[[2]]$coordinates, ring_a)

  named <- FROM_GeoJson_Schema(paste0('{"name":"x","loc":', geom, '}'), geometry_name = "loc")
  testthat::expect_equal(named$loc$coordinates, ring_a)
})


testthat::test_that("random positions with 2 to 5 numbers give the first 2 numbers (reference: base R)", {

  set.seed(1)

  for (rep_i in 1:10) {
    n <- sample(1:40, 1)
    m <- cbind(round(runif(n, -180, 180), 6), round(runif(n, -90, 90), 6))
    m <- m[sample(n, n, replace = TRUE), , drop = FALSE]                            # with duplicated positions
    len <- sample(2:5, n, replace = TRUE)
    txt <- arr(vapply(seq_len(n), function(i) pos_txt(m[i, ], len[i]), ""))
    js <- paste0('{"type":"MultiPoint","coordinates":', txt, '}')
    testthat::expect_equal(FROM_GeoJson(js)$coordinates, m)
    testthat::expect_equal(FROM_GeoJson(js, To_List = TRUE)$coordinates, as_rows(m))
  }
})


testthat::test_that("a Point with 2 or more numbers gives the first 2", {

  for (n in 2:5) {
    js <- paste0('{"type":"Point","coordinates":', pos_txt(c(-120.24, 39.21), n), '}')
    for (to_list in c(FALSE, TRUE)) {
      testthat::expect_equal(FROM_GeoJson(js, To_List = to_list)$coordinates, c(-120.24, 39.21))
      testthat::expect_equal(FROM_GeoJson_Schema(js, To_List = to_list)$coordinates, c(-120.24, 39.21))
    }
    avg <- FROM_GeoJson(js, Average_Coordinates = TRUE)$leaflet_view_coords
    testthat::expect_equal(as.vector(avg), c(-120.24, 39.21))
  }
})


# these come last : without the size checks they can end the R session

testthat::test_that("numbers after the first 2 of a position are ignored (list form) without a warning", {

  for (nam in names(geoms)) {
    g <- geoms[[nam]]
    for (n in c(3, 4, 7)) {
      js <- geom_json(g, n)
      testthat::expect_silent(res <- FROM_GeoJson(js, To_List = TRUE))
      testthat::expect_equal(res$coordinates, as_rows(g$mats), info = paste(nam, n))
      testthat::expect_silent(res <- FROM_GeoJson_Schema(js, To_List = TRUE))
      testthat::expect_equal(res$coordinates, as_rows(g$mats), info = paste(nam, n))
    }
  }
})


testthat::test_that("a Point with fewer than 2 numbers gives an error", {

  msg <- "'Point' .* at least 2 numbers"

  for (member in c(',"coordinates":[]', ',"coordinates":[1]', ',"coordinates":null', '')) {
    pnt <- paste0('{"type":"Point"', member, '}')
    feat <- paste0('{"type":"Feature","id":1,"properties":{},"geometry":', pnt, '}')

    for (js in c(pnt, feat, paste0('{"type":"FeatureCollection","features":[', feat, ']}'),
                 paste0('{"type":"GeometryCollection","geometries":[', pnt, ']}'))) {
      testthat::expect_error(FROM_GeoJson(js), msg, info = js)
      testthat::expect_error(FROM_GeoJson(js, To_List = TRUE), msg, info = js)
      testthat::expect_error(FROM_GeoJson(js, Average_Coordinates = TRUE), msg, info = js)
      testthat::expect_error(FROM_GeoJson_Schema(js), msg, info = js)
    }

    testthat::expect_error(FROM_GeoJson_Schema(paste0('{"loc":', pnt, '}'), geometry_name = "loc"), msg, info = pnt)
  }
})


testthat::test_that("many long positions do not damage the memory of R", {

  pos <- arr(rep(1, 500))
  js <- paste0('{"type":"LineString","coordinates":', arr(rep(pos, 2000)), '}')
  res <- suppressWarnings(FROM_GeoJson(js, To_List = TRUE))
  gc()
  testthat::expect_equal(res$coordinates, rep(list(c(1, 1)), 2000))
})
