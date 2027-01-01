# unusual but valid input, and clear errors for invalid input

to <- TO_GeoJson$new()

dump_feat <- function(props = list(a = 1), id = 1, geometry = list(Point = c(1, 2))) {
  x <- list(id = id, properties = props)
  x["geometry"] <- list(geometry)
  to$Feature(x, stringify = TRUE)$json_dump
}

dump_prop <- function(value) {                                                # the text of a single property
  props <- stats::setNames(vector("list", 1), "a")
  props["a"] <- list(value)
  sub(".*\"properties\": \\{\"a\": (.*)\\}, \"type\".*", "\\1", dump_feat(props))
}

sq <- matrix(c(0, 1, 1, 0, 0, 0, 1, 0), 4, 2)

save_one <- function(id = 1L, props = list(a = 1L), geometry = list(type = "Polygon", coordinates = sq)) {
  save_R_list_Features_2_FeatureCollection(list(list(type = "Feature", id = id, properties = props, geometry = geometry)))
}

multi <- function(...) sprintf('{"type":"%s","coordinates":[%s]}', ..1, paste(c(...)[-1], collapse = ","))

view <- function(js) as.vector(FROM_GeoJson(js, Average_Coordinates = TRUE)$leaflet_view_coords)


testthat::test_that("a feature with an empty geometry is written with null and does not crash R", {

  for (geometry in list(NULL, list(), stats::setNames(list(), character(0)))) {
    txt <- dump_feat(geometry = geometry)
    testthat::expect_true(grepl("\"geometry\": null", txt, fixed = TRUE))
    testthat::expect_null(FROM_GeoJson(txt)$geometry)
  }

  testthat::expect_error(dump_feat(geometry = list(c(1, 2))), "list with the name of a geometry object")
  testthat::expect_error(dump_feat(geometry = c(1, 2)), "list with the name of a geometry object")
})


testthat::test_that("each type of a property gives the expected json text", {

  testthat::expect_identical(dump_prop(NULL), "null")
  testthat::expect_identical(dump_prop("x"), "\"x\"")
  testthat::expect_identical(dump_prop(c("x", NA, "y\"z")), "[\"x\", null, \"y\\\"z\"]")
  testthat::expect_identical(dump_prop(c(TRUE, NA, FALSE)), "[true, null, false]")
  testthat::expect_identical(dump_prop(c(1.5, NA, 2)), "[1.5, null, 2]")
  testthat::expect_identical(dump_prop(1:3), "[1, 2, 3]")
  for (empty in list(character(0), logical(0), integer(0), numeric(0))) testthat::expect_identical(dump_prop(empty), "[]")
  testthat::expect_identical(dump_prop(list()), "{}")
  testthat::expect_identical(dump_prop(list(1, "b", NULL, list(TRUE))), "[1, \"b\", null, [true]]")
  testthat::expect_identical(dump_prop(list(5)), "[5]")
  testthat::expect_identical(dump_prop(list(k = list(1, 2), m = NULL)), "{\"k\": [1, 2], \"m\": null}")
  testthat::expect_error(dump_prop(quote(x)), "invalid type")
  testthat::expect_error(dump_prop(1i), "invalid type")
  testthat::expect_error(dump_prop(complex(0)), "invalid type")
  testthat::expect_error(dump_feat(list(1, 2)), "list with names")
})


testthat::test_that("the text of a factor is written and not its code", {

  f <- factor(c("north", NA, "south"), levels = c("x", "north", "south"))
  testthat::expect_identical(dump_prop(f), "[\"north\", null, \"south\"]")
  testthat::expect_identical(dump_prop(f[1]), "\"north\"")
  testthat::expect_identical(dump_prop(f[2]), "null")
  testthat::expect_identical(FROM_GeoJson(save_one(props = list(a = f[3])))$features[[1]]$properties$a, "south")
  testthat::expect_error(save_one(props = list(a = f[2])), "missing")
})


testthat::test_that("an integer id and features without names can be used", {

  testthat::expect_identical(dump_feat(id = 3L), dump_feat(id = 3))
  testthat::expect_error(dump_feat(id = TRUE), "'id' member")

  f <- list(id = 1, geometry = list(Point = c(1, 2)), properties = list(a = 1))
  dump_col <- function(features) to$FeatureCollection(list(features = features), stringify = TRUE)$json_dump
  reference <- dump_col(list(Feature = f, Feature = f))
  testthat::expect_identical(dump_col(list(f, f)), reference)
  testthat::expect_identical(dump_col(list(first = f, second = f)), reference)
})


testthat::test_that("features that were read can be saved again", {

  feat <- function(id, props) sprintf('{"type":"Feature","id":%s,"properties":%s,"geometry":{"type":"Polygon","coordinates":[[[0,0],[1,0],[1,1],[0,0]]]}}', id, props)
  js <- sprintf('{"type":"FeatureCollection","features":[%s]}', paste(feat("7", '{"a":"x"}'), feat("2.5", "{}"), feat('"q"', '{"b":1.5}'), sep = ","))
  x <- FROM_GeoJson(js)$features
  testthat::expect_identical(FROM_GeoJson(save_R_list_Features_2_FeatureCollection(x))$features, x)
})


testthat::test_that("a numeric id is written as a number that is read back as the same number", {

  testthat::expect_identical(save_one(id = 12), save_one(id = 12L))
  for (id in c(0, -3, 1.5, 12345678901, 2^53, 1e20, 1e-9)) {
    testthat::expect_identical(FROM_GeoJson(save_one(id = id))$features[[1]]$id, id)
  }
})


testthat::test_that("each property is written by its position", {

  txt <- save_one(props = list(a = 1L, a = 2L))
  testthat::expect_true(grepl("{\"a\":1, \"a\":2}", txt, fixed = TRUE))
  testthat::expect_error(save_one(props = list(1, 2)), "list with names")
})


testthat::test_that("a geometry without a type or without coordinates gives an error", {

  for (geometry in list(list(type = "Polygon"), list(coordinates = sq), list(type = "Polygon", coordinates = matrix(0, 0, 2)))) {
    testthat::expect_error(save_one(geometry = geometry))
  }
  testthat::expect_error(save_one(geometry = list(type = "Polygon")), "'type' and the 'coordinates'")
})


testthat::test_that("a FeatureCollection has a 'bbox' only if it is given", {

  path <- tempfile()
  on.exit(unlink(path))
  writeLines('{"type":"Feature","geometry":null,"properties":{}}', path)

  testthat::expect_identical(names(FROM_GeoJson(Features_2Collection(path))), c("features", "type"))
  testthat::expect_identical(FROM_GeoJson(Features_2Collection(path, bbox_vec = c(1, 2, 3, 4)))$bbox, c(1, 2, 3, 4))
})


testthat::test_that("the average leaves out empty polygons, rings and lines", {

  ring <- "[[10,20],[30,40]]"

  testthat::expect_equal(view(multi("MultiPolygon", "[]", paste0("[", ring, "]"), "[]")), c(20, 30))
  testthat::expect_equal(view(multi("MultiPolygon", paste0("[", ring, ",[]]"), "[[]]")), c(20, 30))
  testthat::expect_equal(view(multi("MultiLineString", ring, "[]")), c(20, 30))
  testthat::expect_equal(view(multi("Polygon", ring, "[]")), c(20, 30))
  testthat::expect_length(view(multi("MultiPolygon", "[]", "[[]]")), 0)
})


testthat::test_that("a Polygon without coordinates and an id that is null can be read", {

  empty <- '{"type":"Polygon","coordinates":[]}'
  testthat::expect_identical(FROM_GeoJson(empty), list(type = "Polygon", coordinates = matrix(0, 0, 2)))
  testthat::expect_identical(FROM_GeoJson(empty, To_List = TRUE), list(type = "Polygon", coordinates = list()))

  feat <- sprintf('{"type":"Feature","id":null,"properties":{},"geometry":%s}', empty)
  for (fun in list(FROM_GeoJson, FROM_GeoJson_Schema)) {
    x <- fun(feat)
    testthat::expect_true("id" %in% names(x))
    testthat::expect_null(x$id)
    testthat::expect_identical(x$geometry$coordinates, matrix(0, 0, 2))
  }
})


testthat::test_that("the polygons of a large MultiPolygon keep their order", {

  n <- 3000
  js <- multi("MultiPolygon", sprintf("[[[%d,0],[%d,1]]]", seq_len(n), seq_len(n)))
  x <- FROM_GeoJson(js)$coordinates
  testthat::expect_length(x, n)
  testthat::expect_identical(vapply(x, function(m) m[1, 1], 0), as.numeric(seq_len(n)))
})


testthat::test_that("the error messages name the input and the reason", {

  path <- tempfile()
  on.exit(unlink(path))
  writeLines('{"type":"Point","coordinates":[1,2}', path)

  testthat::expect_error(FROM_GeoJson('{"type":"Point","coordinates":[1,2}'), "not valid json : expected ','")
  testthat::expect_error(FROM_GeoJson(path), paste0("'", path, "' is not valid json : expected ','"), fixed = TRUE)
  testthat::expect_error(FROM_GeoJson("no_such_file.geojson"), "'no_such_file.geojson' is not a path to an existing file")
  testthat::expect_error(Features_2Collection("no_such_file.geojson"), "'no_such_file.geojson' does not exist")
  testthat::expect_error(FROM_GeoJson("null"), "NULL")
  testthat::expect_identical(FROM_GeoJson('{"type":"Point","coordinates":[1,2]} // a comment')$type, "Point")
})


testthat::test_that("a file with a byte order mark and a path that begins with '~' can be read", {

  js <- '{"type":"Point","coordinates":[1,2]}'
  path <- tempfile()
  on.exit(unlink(path))
  writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw(js)), path)
  for (fun in list(FROM_GeoJson, FROM_GeoJson_Schema, shiny_from_JSON)) testthat::expect_identical(fun(path)$type, "Point")
  testthat::expect_identical(Dump_From_GeoJson(path), '{"coordinates": [1, 2], "type": "Point"}')

  testthat::expect_identical(geojsonR:::expand_home(c("~/x", "a~", js, "")), c(path.expand("~/x"), "a~", js, ""))
})


testthat::test_that("an input that is not a single character string gives a clear error", {

  for (bad in list(5, NULL, NA_character_, c("a", "b"), TRUE, character(0))) {
    testthat::expect_error(FROM_GeoJson(bad), "'url_file_string' parameter")
    testthat::expect_error(FROM_GeoJson_Schema(bad), "'url_file_string' parameter")
    testthat::expect_error(FROM_GeoJson_Schema("{}", geometry_name = bad), "'geometry_name' parameter")
    testthat::expect_error(Dump_From_GeoJson(bad), "'url_file' parameter")
    testthat::expect_error(shiny_from_JSON(bad), "'input_file' parameter")
    testthat::expect_error(merge_files(bad, "x"), "'INPUT_FOLDER' parameter")
  }
  testthat::expect_error(merge_files("", "x"), "end in slash")
})
