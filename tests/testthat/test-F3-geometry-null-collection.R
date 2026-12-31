# features without a geometry, a GeometryCollection inside a Feature or another GeometryCollection, long collections

arr <- function(x) paste0("[", paste(x, collapse = ","), "]")

pnt <- function(x, y) paste0('{"type":"Point","coordinates":[', x, ',', y, ']}')

lin <- '{"type":"LineString","coordinates":[[0,0],[4,2]]}'

pol <- '{"type":"Polygon","coordinates":[[[0,0],[4,0],[4,4],[0,0]],[[1,1],[2,1],[2,2],[1,1]]]}'

gcol <- function(...) paste0('{"type":"GeometryCollection","geometries":', arr(c(...)), '}')

# geom = NULL : a feature without a geometry member

feat <- function(geom, a = 1) {
  paste0('{"type":"Feature",', if (!is.null(geom)) paste0('"geometry":', geom, ','), '"properties":{"a":', a, '}}')
}

fcol <- function(...) paste0('{"type":"FeatureCollection","features":', arr(c(...)), '}')

view <- function(js, fun = FROM_GeoJson) as.vector(fun(js, Average_Coordinates = TRUE)$leaflet_view_coords)

readers <- list(FROM_GeoJson = FROM_GeoJson, FROM_GeoJson_Schema = FROM_GeoJson_Schema)


testthat::test_that("a null geometry gives a list element 'geometry' with the value NULL", {

  for (nam in names(readers)) {
    for (to_list in c(FALSE, TRUE)) {
      res <- readers[[nam]](feat("null"), To_List = to_list)
      testthat::expect_identical(res, list(geometry = NULL, properties = list(a = 1), type = "Feature"), info = nam)
    }
  }
})


testthat::test_that("a feature without a geometry member stays without the element 'geometry'", {

  for (nam in names(readers)) {
    testthat::expect_identical(readers[[nam]](feat(NULL)), list(properties = list(a = 1), type = "Feature"), info = nam)
  }
})


testthat::test_that("features without a geometry do not change the other features of a FeatureCollection", {

  geoms <- list("null", pnt(1, 2), NULL, pol, "null", lin, gcol(pnt(3, 4)), "null")
  feats <- vapply(seq_along(geoms), function(i) feat(geoms[[i]], i), character(1))

  for (nam in names(readers)) {
    for (to_list in c(FALSE, TRUE)) {
      res <- readers[[nam]](fcol(feats), To_List = to_list)
      testthat::expect_identical(names(res), c("features", "type"), info = nam)
      testthat::expect_identical(res$features, lapply(feats, readers[[nam]], To_List = to_list), info = nam)
    }
  }
})


testthat::test_that("the average leaves out the features without a geometry, at any position", {

  for (nam in names(readers)) {
    fun <- readers[[nam]]
    located <- c(feat(pnt(1, 2)), feat(pnt(5, 10)))
    testthat::expect_equal(view(fcol(located), fun), c(3, 6), info = nam)
    for (missing in c(feat("null"), feat(NULL), feat('{"type":"LineString","coordinates":[]}'))) {
      testthat::expect_equal(view(fcol(missing, located), fun), c(3, 6), info = nam)
      testthat::expect_equal(view(fcol(located[1], missing, located[2]), fun), c(3, 6), info = nam)
      testthat::expect_equal(view(fcol(located, missing), fun), c(3, 6), info = nam)
      testthat::expect_equal(view(fcol(missing, located[2], missing, missing), fun), c(5, 10), info = nam)
    }
  }
})


testthat::test_that("the average is empty if there is no geometry at all", {

  for (nam in names(readers)) {
    for (js in c(feat("null"), feat(NULL), fcol(), fcol(feat("null")), fcol(feat(NULL), feat("null")),
                 feat(gcol()), fcol(feat(gcol()), feat(gcol(gcol()))))) {
      testthat::expect_length(view(js, readers[[nam]]), 0)
    }
  }
})


testthat::test_that("a GeometryCollection inside a Feature is read as at the top level", {

  for (nam in names(readers)) {
    fun <- readers[[nam]]
    for (js in c(gcol(), gcol(pnt(1, 2)), gcol(pnt(1, 2), lin, pol), gcol(gcol(pnt(1, 2), pol), lin, gcol()))) {
      for (to_list in c(FALSE, TRUE)) {
        top <- fun(js, To_List = to_list)
        testthat::expect_identical(fun(feat(js), To_List = to_list)$geometry, top, info = nam)
        testthat::expect_identical(fun(fcol(feat(js), feat(js)), To_List = to_list)$features[[2]]$geometry, top, info = nam)
      }
      testthat::expect_equal(view(feat(js), fun), view(js, fun), info = nam)
    }
  }
})


testthat::test_that("a nested GeometryCollection gives nested lists", {

  geometry <- function(type, coordinates) list(type = type, coordinates = coordinates)
  collection <- function(...) list(type = "GeometryCollection", geometries = list(...))

  inner <- gcol(pnt(1, 2), lin)
  inner_res <- collection(geometry("Point", c(1, 2)), geometry("LineString", rbind(c(0, 0), c(4, 2))))

  testthat::expect_equal(FROM_GeoJson(gcol(gcol())), collection(collection()))
  testthat::expect_equal(FROM_GeoJson(gcol(inner, pnt(7, 8))), collection(inner_res, geometry("Point", c(7, 8))))
  testthat::expect_equal(FROM_GeoJson(gcol(pnt(7, 8), gcol(inner))), collection(geometry("Point", c(7, 8)), collection(inner_res)))
})


testthat::test_that("the average of a GeometryCollection is the mean of the averages of its geometries", {

  testthat::expect_equal(view(gcol(pnt(1, 2), lin)), c(1.5, 1.5))
  testthat::expect_equal(view(gcol(gcol(pnt(1, 2), lin), pnt(3.5, 4.5))), c(2.5, 3))
  testthat::expect_equal(view(gcol(gcol(), pnt(3.5, 4.5), gcol(gcol()))), c(3.5, 4.5))
  testthat::expect_equal(view(fcol(feat(gcol(pnt(1, 2), lin)), feat("null"), feat(pnt(3.5, 4.5)))), c(2.5, 3))
})


testthat::test_that("random collections give the average of the located points (reference: base R)", {

  set.seed(1)

  for (n in c(1, 2, 3, 10, 50)) {
    xy <- matrix(round(stats::runif(2 * n, -90, 90), 4), n, 2)
    located <- sample(c(TRUE, FALSE), n, replace = TRUE)
    geoms <- ifelse(located, pnt(xy[, 1], xy[, 2]), "null")
    res <- FROM_GeoJson(fcol(vapply(geoms, feat, character(1))), Average_Coordinates = TRUE)

    reference <- if (any(located)) colMeans(xy[located, , drop = FALSE]) else numeric(0)
    testthat::expect_equal(as.vector(res$leaflet_view_coords), reference, info = n)
    testthat::expect_identical(vapply(res$features, function(x) is.null(x$geometry), logical(1)), !located, info = n)
  }
})


testthat::test_that("a geometry that is neither null nor a valid geometry object still gives an error", {

  for (nam in names(readers)) {
    for (geom in c("{}", "5", "[]", '"Point"', '{"type":"Circle","coordinates":[1,2]}', gcol("null"), gcol(gcol("{}")))) {
      testthat::expect_error(readers[[nam]](feat(geom)), info = paste(nam, geom))
      testthat::expect_error(readers[[nam]](fcol(feat(pnt(1, 2)), feat(geom))), info = paste(nam, geom))
    }
  }
})


testthat::test_that("a null geometry named by 'geometry_name' gives a list element with the value NULL", {

  for (nam in c("location", "geometry")) {
    for (average in c(FALSE, TRUE)) {
      for (to_list in c(FALSE, TRUE)) {
        fun <- function(js) FROM_GeoJson_Schema(js, geometry_name = nam, Average_Coordinates = average, To_List = to_list)

        res <- fun(paste0('{"a":1,"', nam, '":null,"name":"x"}'))
        testthat::expect_identical(res, stats::setNames(list(1, NULL, "x"), c("a", nam, "name")), info = nam)
        testthat::expect_identical(res, FROM_GeoJson_Schema(paste0('{"a":1,"', nam, '":null,"name":"x"}')), info = nam)

        testthat::expect_identical(fun(paste0('{"', nam, '":null}')), stats::setNames(list(NULL), nam), info = nam)
      }
    }
  }
})


testthat::test_that("a null member does not change the geometry named by 'geometry_name'", {

  for (geom in c(pnt(1, 2), lin, pol, gcol(pnt(1, 2), lin), gcol())) {
    for (to_list in c(FALSE, TRUE)) {
      res <- FROM_GeoJson_Schema(paste0('{"a":null,"location":', geom, ',"z":null}'), geometry_name = "location", To_List = to_list)
      testthat::expect_identical(res, list(a = NULL, location = FROM_GeoJson(geom, To_List = to_list), z = NULL), info = geom)
    }
    res <- FROM_GeoJson_Schema(paste0('{"a":null,"location":', geom, '}'), geometry_name = "location", Average_Coordinates = TRUE)
    testthat::expect_identical(res$location, FROM_GeoJson(geom, Average_Coordinates = TRUE), info = geom)
  }
})


testthat::test_that("an object without the member 'geometry_name' stays without it, and an invalid geometry still gives an error", {

  testthat::expect_identical(FROM_GeoJson_Schema('{"name":"x"}', geometry_name = "location"), list(name = "x"))

  for (geom in c("{}", "5", "[]", '"Point"', "false", '{"type":null}', '{"type":"Circle","coordinates":[1,2]}', gcol("null"))) {
    testthat::expect_error(FROM_GeoJson_Schema(paste0('{"location":', geom, '}'), geometry_name = "location"), info = geom)
  }
})


testthat::test_that("arrays of 0, 1, 2 and more items keep their items, their order and their types", {

  testthat::expect_identical(shiny_from_JSON("[]"), list())
  testthat::expect_identical(shiny_from_JSON("[null]"), list(NULL))
  testthat::expect_identical(shiny_from_JSON("[null,1]"), list(NULL, 1))
  testthat::expect_identical(shiny_from_JSON('[1,"a",true,null,[],[[2],null],{"k":[3,null]}]'),
                             list(1, "a", TRUE, NULL, list(), list(list(2), NULL), list(k = list(3, NULL))))
  testthat::expect_identical(shiny_from_JSON(arr(1:1000)), as.list(as.numeric(1:1000)))
  testthat::expect_identical(FROM_GeoJson(fcol())$features, list())
  testthat::expect_identical(FROM_GeoJson(gcol())$geometries, list())
})


# the same number of items is read in long texts of 10000 items and in short texts of 250 items : the CPU time is about the
# same if it is linear. The best of 2 runs of each, in turns

linear_time <- function(fun, text, times = 1) {

  short <- text(250)
  long <- text(10000)

  timing <- function(js, n) {
    res <- system.time(for (i in seq_len(n)) fun(js))
    c(cpu = sum(res[c("user.self", "sys.self")]), elapsed = res[["elapsed"]])
  }

  runs <- replicate(2,c(short = timing(short, 40 * times), long = timing(long, times)))
  best <- apply(runs, 1, min)

  if (best[["short.elapsed"]] > 1.5 * best[["short.cpu"]]) testthat::skip("the machine is too busy for a speed test")

  best[["long.cpu"]] / best[["short.cpu"]]
}


testthat::test_that("the time to read a FeatureCollection, a GeometryCollection or an array is linear", {

  testthat::skip_on_cran()

  feats <- function(n) fcol(rep(feat(pnt(1.5, 2.5)), n))
  geoms <- function(n) gcol(rep(pnt(1.5, 2.5), n))
  items <- function(n) arr(rep(1.5, n))

  testthat::expect_lt(linear_time(FROM_GeoJson, feats), 2)
  testthat::expect_lt(linear_time(FROM_GeoJson_Schema, feats), 2)
  testthat::expect_lt(linear_time(FROM_GeoJson, geoms), 2)
  testthat::expect_lt(linear_time(shiny_from_JSON, items, times = 5), 2)
})
