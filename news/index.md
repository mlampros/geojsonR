# Changelog

## geojsonR 1.1.3

- *FROM_GeoJson* and *FROM_GeoJson_Schema* now read positions with more
  than two numbers (such as an altitude) in all geometry types: the
  first two numbers are returned and the further ones are ignored, as
  was already the case for a *Point*. Before, such data gave an error,
  or could crash R with *To_List = TRUE*. A *Point* with fewer than two
  numbers now gives a clear error instead of crashing R. The results for
  positions with two numbers do not change
- *save_R_list_Features_2_FeatureCollection* now writes every polygon of
  a *MultiPolygon* with its own holes (before, the first polygon could
  be written again in place of a later one), and chooses the nesting of
  the coordinates from the geometry type, so that a *Polygon* given as a
  list of matrices and a *MultiPolygon* with a single polygon are valid
  GeoJson. Quotes, backslashes and line breaks in the *id* and in the
  names and values of the *properties* are escaped. The output changes
  for these inputs
- *save_R_list_Features_2_FeatureCollection* now gives an error for
  missing or non-finite values (*NA*, *NaN*, *Inf*) in the *id*, the
  *properties* or the *coordinates*, for empty lists or matrices inside
  a list of *coordinates*, and for a Feature that does not have exactly
  the attributes *type*, *id*, *properties* and *geometry*. Before, most
  of these inputs gave invalid GeoJson
- *save_R_list_Features_2_FeatureCollection* and *merge_files* now give
  an error if the output file can not be written
- *FROM_GeoJson* and *FROM_GeoJson_Schema* now read a *Feature* without
  a location (*“geometry”: null*, returned as a list element *geometry*
  with the value NULL) and a *GeometryCollection* inside a *Feature* or
  another *GeometryCollection*. Before, a single such feature stopped
  the reading of the whole data. With *Average_Coordinates = TRUE* the
  features without coordinates are left out of the average, which is
  empty if there are none with coordinates. In *FROM_GeoJson_Schema* the
  geometry object given by *geometry_name* can be *null* too (such as
  *“location”: null*) and is returned as NULL. The results for data that
  could be read before do not change
- *FROM_GeoJson*, *FROM_GeoJson_Schema* and *shiny_from_JSON* read long
  collections and arrays faster and with less memory: the time now grows
  linearly with the number of items and no longer quadratically
- The *Feature* and *FeatureCollection* methods of *TO_GeoJson* now
  write a missing value (*NA*) in the *properties* as *null* for all
  types, also inside integer vectors. Before, only a numeric *NA* became
  *null*: a logical *NA* was written as *true*, an integer *NA* as
  *-2147483648* and a character *NA* as the text *“NA”*. The *json_dump*
  changes for these inputs
- *save_R_list_Features_2_FeatureCollection* now writes the
  *coordinates* and the numeric *properties* so that the same numbers
  are read back. Before, all numbers were rounded to 6 decimals without
  a message (*1.23e-8* was saved as *0.000000*). The output changes only
  for numbers that need more than 6 decimals: they are written with up
  to 17 significant digits
- The *Feature* method of *TO_GeoJson* does not crash R any more if the
  *geometry* is an empty list with names. A *geometry* that is *NULL* or
  an empty list gives a *Feature* without a location (*“geometry”:
  null*)
- The *Feature* and *FeatureCollection* methods of *TO_GeoJson* now
  accept an *id* of type integer, *features* without names, and
  *properties* that are *NULL*, character or logical vectors, empty, or
  lists without names (written as arrays). Each item of the *features*
  is written with the type *“Feature”*
- *TO_GeoJson* and *save_R_list_Features_2_FeatureCollection* now write
  the text of a *factor*. Before, its integer code was written
- *save_R_list_Features_2_FeatureCollection* now accepts a numeric *id*
  (as returned by *FROM_GeoJson*) and an empty list of *properties*. It
  writes each value if a name of the *properties* appears more than once
  (before, the first value was written again), and gives an error if the
  *type* or the *coordinates* are missing (before, the output was
  invalid json)
- *Features_2Collection* does not write an empty *bbox* any more if the
  *bbox_vec* parameter is *NULL*
- The average coordinates leave out empty lines, rings and polygons.
  Before, the average of a *MultiPolygon* with an empty polygon was
  wrong
- *FROM_GeoJson* and *FROM_GeoJson_Schema* read a *MultiPolygon* with
  many polygons faster (the time grew quadratically), and they also read
  a *Polygon* with empty *coordinates*. *FROM_GeoJson* also reads a
  *Feature* with *“id”: null*
- The error messages for invalid input now name the file or the input
  and the reason given by the json parser. Paths that begin with *~* and
  files that begin with a UTF-8 byte order mark can be used. I fixed the
  checks of the input parameters, which let a wrong type of length 1 or
  more than one character string pass
- I added *R_forceSymbols* to the *init.c* file to remove the NOTE of
  the CRAN checks about the registration of the native routines
- I removed the links of the vignette to the *shinyapps.io*
  applications, which are not available any more, and I updated the
  remaining links of the vignette and the README.md file
- I removed the *SystemRequirements* field from the DESCRIPTION file:
  the *libarmadillo* system library is not required, because the
  *RcppArmadillo* package includes the Armadillo library
- I added GitHub Actions workflows for the R CMD check, the package
  website and the CRAN release, and I removed the *tic* files

## geojsonR 1.1.2

CRAN release: 2025-01-13

- I fixed broken url’s
- I removed the `#define NDEBUG` from the `TO_geojson.cpp` and
  `FROM_geojson.cpp` files
- I added the `#include <cstdint>` to the `json11.cpp` file
- I removed the `CXX_STD = CXX11` flag from the `Makevars` files

## geojsonR 1.1.1

CRAN release: 2023-01-12

- I modified the *json11.cpp* file by excluding the *using std::move*
  from the top of the file and converting all *move* to *std::move* to
  remove the significant warning *“warning: unqualified call to
  ‘std::move’ \[-Wunqualified-std-cast-call\]”*

## geojsonR 1.1.0

CRAN release: 2021-05-04

- I’ve added the *CITATION* file in the *inst* directory listing all
  papers and software used in the *geojsonR* package
- I’ve removed *Lazydata* from the DESCRIPTION file

## geojsonR 1.0.9

CRAN release: 2021-03-07

- I’ve adjusted the tolerance value in the test-case of the
  *save_R_list_Features_2_FeatureCollection* function (file
  ‘test-geojson.R’) because it threw an error in 2 operating systems. I
  also replaced the invalid url’s in the vignette.

## geojsonR 1.0.8

CRAN release: 2020-03-18

- I’ve added the *save_R_list_Features_2_FeatureCollection* function and
  I’ve modified the *typeof_item* method of the *GeoJson_Collections*
  C++ class to accept also input objects of type integer.

## geojsonR 1.0.7

CRAN release: 2019-08-07

- I’ve added the *write_path* and *verbose* parameters to the
  *Features_2Collection* function
- I’ve added error handling in the *parse_geojson_string* and
  *parse_geojson_objects* methods of the *From_GeoJson_geometries* C++
  class to account for cases where the output of the
  *json11::Json::parse* function is a NULL object ( I’ve included also a
  test case for demonstration )

## geojsonR 1.0.6

CRAN release: 2018-09-23

I fixed minor typos in the .cpp files

## geojsonR 1.0.5

CRAN release: 2018-07-21

I modified the R functions which made a connection to Url’s (previously
the connection was not closed in an appropriate way producing that way a
warning)

## geojsonR 1.0.4

CRAN release: 2017-11-30

I modified the *Makevars* files to allow *OpenMP* usage. The *geojsonR*
package is not parallelized, however the *Armadillo* library uses
*OpenMP* internally to improve the execuction time of the functions.

## geojsonR 1.0.3

CRAN release: 2017-09-05

I added the *merge_files* function.

## geojsonR 1.0.2

CRAN release: 2017-08-03

I added the *FROM_GeoJson_Schema* function. This function is appropriate
when the property-names do not match exactly the *RFC 7946*
specification ( for instance if the *geometry-object-name* appears as
*location*, as is the case sometimes in mongodb queries ). This way one
can avoid unnecessary errors when reading *geojson* files/strings.

## geojsonR 1.0.1

CRAN release: 2017-03-30

I added a Vignette and corrected mistakes of the examples in the
documentation

## geojsonR 1.0.0

CRAN release: 2017-03-28
