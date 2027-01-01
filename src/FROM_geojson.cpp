
/**
 * Copyright (C) 2017 Lampros Mouselimis
 *
 * @file FROM_geojson.cpp
 *
 * @author Lampros Mouselimis
 *
 * @date February - March 2017
 *
 * @Notes: reads GeoJson from file / url / character-string
 *
 * @last_modified: March 2020
 *
 **/


# include <RcppArmadillo.h>
// [[Rcpp::depends("RcppArmadillo")]]
// [[Rcpp::plugins(cpp11)]]


#include <iostream>
#include <sstream>
#include <string>
#include <fstream>
#include <dirent.h>
#include <map>
#include <cstdio>
#include <cstdlib>

#include <R.h>
#include <Rinternals.h>

#include "json11.h"



// class to parse geojson geometries [ except for multi-polygon ]
//


class From_GeoJson_geometries {

private:

  arma::rowvec flatten_coords_pr;

  // how many numbers of a position are read : at most the first 2 (longitude, latitude), further ones (such as an altitude) are ignored
  //

  static unsigned int position_size(const json11::Json::array& position) {

    return position.size() > 2 ? 2 : position.size();
  }

  // adds the mean of the coordinates as the next row of 'averages' [ an empty line, ring or polygon has no mean and is left out ]
  //

  static void add_mean(arma::mat& averages, unsigned int& count, const arma::mat& coords) {

    if (coords.n_rows == 0) return;

    averages.row(count) = arma::mean(coords, 0);

    count++;
  }

  // the mean of the first 'count' rows of 'averages' [ empty if there are none ]
  //

  static arma::rowvec mean_of_rows(arma::mat& averages, unsigned int count) {

    averages.resize(count, 2);

    return arma::conv_to< arma::rowvec >::from(arma::mean(averages, 0));
  }


public:

  From_GeoJson_geometries() { }


  // switch (if-else) function for the geometry-objects
  //

  Rcpp::List geom_OBJ(std::string geom_OBJECT, json11::Json input_obj, int polygon_size = 1, bool average_coordinates = false, bool to_list = false) {       // 'average_coordinates' of geojson object is needed (indirectly) in leaflet's "setView()"

    Rcpp::List switch_OBJ;

    if (geom_OBJECT == "Point") {

      json11::Json::array tmp_point = input_obj["coordinates"].array_items();

      if (tmp_point.size() < 2) {

        Rcpp::stop("the 'coordinates' of a 'Point' must have at least 2 numbers (longitude and latitude) --> geom_OBJ() function");
      }

      Rcpp::NumericVector res_point(2);                                             // in case of 'Point' by default return an Rcpp::NumericVector

      res_point[0] = tmp_point[0].number_value();

      res_point[1] = tmp_point[1].number_value();

      switch_OBJ["unlist_OBJ"] = res_point;

      if (average_coordinates && !to_list) {

        flatten_coords_pr.set_size(2);

        flatten_coords_pr(0) = tmp_point[0].number_value();

        flatten_coords_pr(1) = tmp_point[1].number_value();
      }
    }

    else if (geom_OBJECT == "LineString" || geom_OBJECT == "MultiPoint" || (geom_OBJECT == "Polygon" && polygon_size <= 1)) {

      json11::Json::array tmp_array;

      if (geom_OBJECT == "Polygon") {

        tmp_array = input_obj["coordinates"][0].array_items();}                 // array_item[0] in case of polygon-without-interior-rings [ no items if the coordinates are empty ]

      if (geom_OBJECT == "LineString" || geom_OBJECT == "MultiPoint") {

        tmp_array = input_obj["coordinates"].array_items();
      }

      unsigned int size_array = tmp_array.size();

      arma::mat tmp_RES_(size_array, 2);                                  // initialize to_list = F

      Rcpp::List tmp_RES_LIST(size_array);                                // initialize to_list = T

      for (unsigned int i = 0; i < size_array; i++) {

        json11::Json::array inner_array = tmp_array[i].array_items();

        unsigned int size_pos = position_size(inner_array);

        arma::rowvec inner_vec(size_pos);                                 // initialize to_list = F

        Rcpp::NumericVector res_LMP_sizeONE(2);                           // initialize to_list = T

        for (unsigned int j = 0; j < size_pos; j++) {

          if (to_list) {

            res_LMP_sizeONE[j] = inner_array[j].number_value();}

          else {

            inner_vec(j) = inner_array[j].number_value();
          }
        }

        if (to_list) {

          tmp_RES_LIST[i] = res_LMP_sizeONE;}

        else {

          tmp_RES_.row(i) = inner_vec;
        }
      }

      if (average_coordinates && !to_list) {

        flatten_coords_pr = arma::conv_to< arma::rowvec >::from(arma::mean(tmp_RES_, 0));
      }

      if (to_list) {

        switch_OBJ["unlist_OBJ"] = tmp_RES_LIST;
      }

      else {

        switch_OBJ["unlist_OBJ"] = tmp_RES_;
      }
    }

    else if (geom_OBJECT == "MultiLineString" || (geom_OBJECT == "Polygon" && polygon_size > 1)) {

      json11::Json::array poly_tmp = input_obj["coordinates"].array_items();

      unsigned int inner_poly_size = poly_tmp.size();

      Rcpp::List tmp_RES_poly_interior(inner_poly_size);

      unsigned int ITER_AVG = 0;

      arma::mat outer_avg;

      if (average_coordinates && !to_list) {

        outer_avg.set_size(inner_poly_size, 2);
      }

      for (unsigned int k = 0; k < inner_poly_size; k++) {

        json11::Json::array tmp_array = poly_tmp[k].array_items();

        unsigned int size_array = tmp_array.size();

        arma::mat coord_mat(size_array, 2);

        Rcpp::List tmp_RES_LIST_MP(size_array);

        for (unsigned int i = 0; i < size_array; i++) {

          json11::Json::array inner_array = tmp_array[i].array_items();

          unsigned int size_pos = position_size(inner_array);

          arma::rowvec inner_vec(size_pos);

          Rcpp::NumericVector res_LMP_sizeMULTI(2);

          for (unsigned int j = 0; j < size_pos; j++) {

            if (to_list) {

              res_LMP_sizeMULTI[j] = inner_array[j].number_value();}

            else {

              inner_vec(j) = inner_array[j].number_value();
            }
          }

          if (to_list) {

            tmp_RES_LIST_MP[i] = res_LMP_sizeMULTI;}

          else {

            coord_mat.row(i) = inner_vec;
          }
        }

        if (average_coordinates && !to_list) {

          add_mean(outer_avg, ITER_AVG, coord_mat);
        }

        if (to_list) {

          tmp_RES_poly_interior[k] = tmp_RES_LIST_MP;}

        else {

          tmp_RES_poly_interior[k] = coord_mat;
        }
      }

      if (average_coordinates && !to_list) {

        flatten_coords_pr = mean_of_rows(outer_avg, ITER_AVG);
      }

      switch_OBJ.push_back(tmp_RES_poly_interior);
    }

    else if (geom_OBJECT == "MultiPolygon") {

      json11::Json::array tmp_mlpol = input_obj["coordinates"].array_items();

      unsigned int outer_size = tmp_mlpol.size();

      unsigned int not_empty = 0;                                         // an empty polygon is left out

      for (unsigned int k = 0; k < outer_size; k++) {

        if (!tmp_mlpol[k].array_items().empty()) not_empty++;
      }

      switch_OBJ = Rcpp::List(not_empty);

      unsigned int ITER_POL = 0;

      unsigned int ITER_AVG = 0;

      arma::mat outer_avg;

      if (average_coordinates && !to_list) {

        outer_avg.set_size(outer_size, 2);
      }

      for (unsigned int k = 0; k < outer_size; k++) {

        json11::Json array_item = tmp_mlpol[k];

        int tmp_size_array = array_item.array_items().size();

        if (tmp_size_array == 1) {

          json11::Json::array tmp_array = array_item[0].array_items();                         // array_item[0] in case of polygon-without-interior-rings  [ multi-polygon --version ]

          unsigned int size_array = tmp_array.size();

          arma::mat tmp_RES_(size_array, 2);

          Rcpp::List tmp_RES_LIST_MPoly(size_array);

          for (unsigned int i = 0; i < size_array; i++) {

            json11::Json::array inner_array = tmp_array[i].array_items();

            unsigned int size_pos = position_size(inner_array);

            arma::rowvec inner_vec(size_pos);

            Rcpp::NumericVector res_MPoly(2);

            for (unsigned int j = 0; j < size_pos; j++) {

              if (to_list) {

                res_MPoly[j] = inner_array[j].number_value();}

              else {

                inner_vec(j) = inner_array[j].number_value();
              }
            }

            if (to_list) {

              tmp_RES_LIST_MPoly[i] = res_MPoly;}

            else {

              tmp_RES_.row(i) = inner_vec;
            }
          }

          if (average_coordinates && !to_list) {

            add_mean(outer_avg, ITER_AVG, tmp_RES_);
          }

          if (to_list) {

            switch_OBJ[ITER_POL++] = tmp_RES_LIST_MPoly;}

          else {

            switch_OBJ[ITER_POL++] = tmp_RES_;
          }
        }

        if (tmp_size_array > 1) {

          json11::Json::array poly_tmp = array_item.array_items();                             // multi-polygon [ polygon WITH interior --version ]

          unsigned int inner_poly_size = poly_tmp.size();

          Rcpp::List tmp_RES_poly_interior(inner_poly_size);

          unsigned int ITER_AVG_SEC = 0;

          arma::mat outer_avg_sec;

          if (average_coordinates && !to_list) {

            outer_avg_sec.set_size(inner_poly_size, 2);
          }

          for (unsigned int k1 = 0; k1 < inner_poly_size; k1++) {

            json11::Json::array tmp_array = poly_tmp[k1].array_items();

            unsigned int size_array = tmp_array.size();

            arma::mat coord_mat(size_array, 2);

            Rcpp::List tmp_RES_LIST_MPolyMULTI(size_array);

            for (unsigned int i = 0; i < size_array; i++) {

              json11::Json::array inner_array = tmp_array[i].array_items();

              unsigned int size_pos = position_size(inner_array);

              arma::rowvec inner_vec(size_pos);

              Rcpp::NumericVector res_MPolyMULTI(2);

              for (unsigned int j = 0; j < size_pos; j++) {

                if (to_list) {

                  res_MPolyMULTI[j] = inner_array[j].number_value();}

                else {

                  inner_vec(j) = inner_array[j].number_value();
                }
              }

              if (to_list) {

                tmp_RES_LIST_MPolyMULTI[i] = res_MPolyMULTI;}

              else {

                coord_mat.row(i) = inner_vec;
              }
            }

            if (average_coordinates && !to_list) {

              add_mean(outer_avg_sec, ITER_AVG_SEC, coord_mat);
            }

            if (to_list) {

              tmp_RES_poly_interior[k1] = tmp_RES_LIST_MPolyMULTI;}

            else {

              tmp_RES_poly_interior[k1] = coord_mat;
            }
          }

          if (average_coordinates && !to_list) {

            outer_avg_sec.resize(ITER_AVG_SEC, 2);

            add_mean(outer_avg, ITER_AVG, outer_avg_sec);
          }

          switch_OBJ[ITER_POL++] = tmp_RES_poly_interior;
        }
      }

      if (average_coordinates && !to_list) {

        flatten_coords_pr = mean_of_rows(outer_avg, ITER_AVG);
      }
    }

    else {

      Rcpp::stop("invalid GeoJson geometry object --> geom_OBJ() function");
    }

    return switch_OBJ;
  }


  // return average_coordinates
  //

  arma::rowvec return_COORDS() {

    return flatten_coords_pr;
  }


  // adds the average of the last geometry (if it has one) as the next row of 'averages' and clears the private-variable
  //

  void add_average(arma::mat& averages, unsigned int& count) {

    if (flatten_coords_pr.n_elem == 2) {

      averages.row(count) = flatten_coords_pr;

      count++;
    }

    flatten_coords_pr.clear();
  }


  // the average of the first 'count' rows of 'averages' [ empty if there are none ]
  //

  void average_of_averages(arma::mat& averages, unsigned int count) {

    flatten_coords_pr = mean_of_rows(averages, count);
  }


  // any geometry-object, including a (nested) geometry-collection
  //

  Rcpp::List any_geometry(const json11::Json& input_geom, bool average_coordinates, bool to_list) {

    std::string res_type = input_geom["type"].string_value();

    if (res_type == "GeometryCollection") {

      return geom_collection_OBJ(input_geom, average_coordinates, to_list);
    }

    int polygon_size = input_geom["coordinates"].array_items().size();

    Rcpp::List RES_geom;

    RES_geom["type"] = res_type;

    if (res_type == "Point" || res_type == "LineString" || res_type == "MultiPoint" || (res_type == "Polygon" && polygon_size <= 1)) {

      RES_geom["coordinates"] = geom_OBJ(res_type, input_geom, polygon_size, average_coordinates, to_list)["unlist_OBJ"];}         // unlist object

    else {

      RES_geom["coordinates"] = geom_OBJ(res_type, input_geom, polygon_size, average_coordinates, to_list);
    }

    return RES_geom;
  }


  // the 'geometry' member of a "Feature" [ null, if the feature has no location : R's NULL ]
  //

  SEXP feature_geometry(const json11::Json& input_geom, bool average_coordinates, bool to_list) {

    if (input_geom.is_null()) return R_NilValue;

    return any_geometry(input_geom, average_coordinates, to_list);
  }


  // geometry-collection
  //

  Rcpp::List geom_collection_OBJ(json11::Json parse_geom, bool average_coordinates = false, bool to_list = false) {              // 'average_coordinates' of geojson object is needed (indirectly) in leaflet's "setView()"

    Rcpp::List RES_col;

    json11::Json::array col_array = parse_geom["geometries"].array_items();

    RES_col["type"] = parse_geom["type"].string_value();

    unsigned int SIZE = col_array.size();

    Rcpp::List geoms_tmp(SIZE);

    unsigned int ITER_AVG = 0;

    arma::mat outer_avg;

    if (average_coordinates && !to_list) {

      outer_avg.set_size(SIZE, 2);
    }

    for (unsigned int f = 0; f < SIZE; f++) {

      geoms_tmp[f] = any_geometry(col_array[f], average_coordinates, to_list);

      if (average_coordinates && !to_list) {

        add_average(outer_avg, ITER_AVG);
      }
    }

    if (average_coordinates && !to_list) {

      average_of_averages(outer_avg, ITER_AVG);
    }

    RES_col["geometries"] = geoms_tmp;

    return RES_col;
  }



  // secondary function for the "Feature" GeoJson object [ to process the "properties" member recursively ]
  //

  SEXP recursive_switch(json11::Json json) {             // json["properties"][ITEM]  AND use by default ITEM = "NULL" only in case of an array

    if (json.is_string()) {

      return Rcpp::wrap(json.string_value());}

    else if (json.is_bool()) {

      return Rcpp::wrap(json.bool_value());}

    else if (json.is_null()) {

      return Rcpp::wrap(R_NilValue);}                                                  // assign R's NULL value

    else if (json.is_number()) {

      return Rcpp::wrap(json.number_value());}

    else if (json.is_array()) {

      const json11::Json::array& tmp_items = json.array_items();

      Rcpp::List recurs_out_array(tmp_items.size());

      for (unsigned int i = 0; i < tmp_items.size(); i++) {

        recurs_out_array[i] = recursive_switch(tmp_items[i]);                           // recursion of 'arrays' for geojson files is limited only to the "properties" member (unknown depth of array AND unknown type of item of each array). This because recursion is slower than a for loop
      }

      return recurs_out_array;
    }

    else if (json.is_object()) {

      Rcpp::List recurs_out;

      for (auto& second_item : json.object_items()) {

        std::string SEC_ITEM = second_item.first;

        recurs_out[SEC_ITEM] = Rcpp::wrap(recursive_switch(json[SEC_ITEM]));             // recursion for properties [ unknown depth ]
      }

      return recurs_out;
    }

    else {

      Rcpp::stop("invalid Json object --> recursive_switch() function");
    }
  }


  // geojson object : "Feature"
  //

  Rcpp::List feature_OBJ(json11::Json input_obj, bool flatten_coords = false, bool average_coordinates = false, bool to_list = false) {     // 'flatten_coords' and 'average_coordinates' of geojson object is needed (indirectly) in leaflet's "setView()"

    Rcpp::List RES_feat;

    for (auto& iter : input_obj.object_items()) {

      if (iter.first == "type") {

        RES_feat["type"] = iter.second.string_value();}

      else if (iter.first == "id" || iter.first == "_id") {                 // exception : some geojson feature-files have the 'id' member with an underscore [ in any case create an 'id' in the resulted list ]

        if (iter.second.is_number()) {

          RES_feat["id"] = iter.second.number_value();}

        else if (iter.second.is_string()) {

          RES_feat["id"] = iter.second.string_value();}

        else if (iter.second.is_null()) {

          RES_feat["id"] = R_NilValue;}

        else {

          Rcpp::stop("invalid type for the 'id' member --> feature_geojson_sequential() function");
        }
      }

      else if (iter.first == "bbox") {

        std::vector<json11::Json> tmp_arr = iter.second.array_items();

        std::vector<double> bbox_vec;

        for (auto& it : tmp_arr) {

          bbox_vec.push_back(it.number_value());
        }

        RES_feat["bbox"] = bbox_vec;
      }

      else if (iter.first == "geometry") {

        RES_feat["geometry"] = feature_geometry(iter.second, average_coordinates, to_list);
      }

      else if (iter.first == "properties" && !flatten_coords) {

        Rcpp::List tmp_prop;

        for (auto& item_prop : input_obj["properties"].object_items()) {

          std::string first_item = item_prop.first;

          tmp_prop[first_item] = recursive_switch(input_obj["properties"][first_item]);
        }

        RES_feat["properties"] = tmp_prop;
      }
    }

    return RES_feat;
  }



  // geojson object : "Feature"  [ used in the 'schema' function ]
  //

  Rcpp::List feature_OBJ_schema(json11::Json input_obj, bool average_coordinates = false, bool to_list = false) {     // 'flatten_coords' and 'average_coordinates' of geojson object is needed (indirectly) in leaflet's "setView()"

    Rcpp::List RES_feat;

    for (auto& iter : input_obj.object_items()) {

      if (iter.first == "geometry") {                                                           // In 'Feature' the property-name of each geometry-object is 'geometry'

        RES_feat["geometry"] = feature_geometry(iter.second, average_coordinates, to_list);
      }

      else {

        RES_feat[iter.first] = recursive_switch(iter.second);
      }
    }

    return RES_feat;
  }


  // geojson object : "FeatureCollection"
  //

  Rcpp::List feature_collection_geojson(json11::Json input_obj, bool flatten_coords = false, bool average_coordinates = false, bool to_list = false) {         // 'flatten_coords' and 'average_coordinates' of geojson object is needed (indirectly) in leaflet's "setView()"

    Rcpp::List RES_feat_col;

    for (auto& iter : input_obj.object_items()) {

      if (iter.first == "type") {

        RES_feat_col["type"] = iter.second.string_value();}

      else if (iter.first == "bbox") {

        std::vector<double> bbox_vec;

        for (auto& num : iter.second.array_items()) {

          bbox_vec.push_back(num.number_value());
        }

        RES_feat_col["bbox"] = bbox_vec;
      }

      else if (iter.first == "features") {

        json11::Json::array tmp_arr = input_obj["features"].array_items();

        Rcpp::List lst_feats(tmp_arr.size());

        unsigned int ITER_AVG = 0;

        arma::mat outer_avg;

        if (average_coordinates && !to_list) {

          outer_avg.set_size(tmp_arr.size(), 2);
        }

        for (unsigned int i = 0; i < tmp_arr.size(); i++) {

          lst_feats[i] = feature_OBJ(tmp_arr[i], flatten_coords, average_coordinates, to_list);

          if (average_coordinates && !to_list) {

            add_average(outer_avg, ITER_AVG);
          }
        }

        if (average_coordinates && !to_list) {

          average_of_averages(outer_avg, ITER_AVG);
        }

        RES_feat_col["features"] = lst_feats;
      }
    }

    return RES_feat_col;
  }



  // geojson object : "FeatureCollection"     [ used in the 'schema' function ]
  //

  Rcpp::List feature_collection_geojson_schema(json11::Json input_obj, bool average_coordinates = false, bool to_list = false) {         // 'flatten_coords' and 'average_coordinates' of geojson object is needed (indirectly) in leaflet's "setView()"

    Rcpp::List RES_feat_col;

    for (auto& iter : input_obj.object_items()) {

      if (iter.first == "features") {

        json11::Json::array tmp_arr = input_obj["features"].array_items();

        Rcpp::List lst_feats(tmp_arr.size());

        unsigned int ITER_AVG = 0;

        arma::mat outer_avg;

        if (average_coordinates && !to_list) {

          outer_avg.set_size(tmp_arr.size(), 2);
        }

        for (unsigned int i = 0; i < tmp_arr.size(); i++) {

          lst_feats[i] = feature_OBJ_schema(tmp_arr[i], average_coordinates, to_list);        // In 'FeatureCollection' the property-name of each geometry-object is 'geometry'

          if (average_coordinates && !to_list) {

            add_average(outer_avg, ITER_AVG);
          }
        }

        if (average_coordinates && !to_list) {

          average_of_averages(outer_avg, ITER_AVG);
        }

        RES_feat_col[iter.first] = lst_feats;
      }

      else {

        RES_feat_col[iter.first] = recursive_switch(iter.second);
      }
    }

    return RES_feat_col;
  }



  // check if input-file exists
  //

  bool file_exists(std::string fileName) {

    std::ifstream infile(fileName);

    return infile.good();
  }


  // parse a json character string [ 'input_name' is the name of the input in the error message ]
  //

  json11::Json parse_text(std::string& text, const std::string& input_name) {

    if (text.compare(0, 3, "\xEF\xBB\xBF") == 0) text.erase(0, 3);                            // byte order mark, which some programs add to the beginning of a UTF-8 file

    std::string Error_Message;

    json11::Json json_input = json11::Json::parse(text, Error_Message, json11::JsonParse::COMMENTS);

    if (json_input.is_null()) {

      if (!Error_Message.empty()) Rcpp::stop(input_name + " is not valid json : " + Error_Message);

      Rcpp::stop("The output json object is NULL! See if any of the input data objects is not a valid json data type!");
    }

    return json_input;
  }


  // parse the geo-json objects
  //

  json11::Json parse_geojson_objects(std::string input_data) {

    std::fstream myfile(input_data, std::fstream::in);

    if (!myfile.is_open()) Rcpp::stop("the file '" + input_data + "' does not exist or can not be opened");

    std::string data_in;

    char chs;

    while (myfile >> std::noskipws >> chs) {

      data_in += chs;
    }

    return parse_text(data_in, "the content of the file '" + input_data + "'");
  }


  // input a geojson character string (rather than a path to a file)
  //

  json11::Json parse_geojson_string(std::string character_string) {

    std::string start = character_string.substr(0, 100);

    bool looks_like_json = start.find_first_of("{[") != std::string::npos;

    return parse_text(character_string, looks_like_json ? "the input character string" : "the input '" + start + "' is not a path to an existing file and it");
  }


  // helper function [ for 'export_From_geojson' and 'export_From_geojson_schema' ]
  //

  Rcpp::List helper_geom_objects(From_GeoJson_geometries prs, json11::Json tmp_prs, bool flatten_coords = false,

                                 bool average_coordinates = false, bool schema = false, bool to_list = false) {

    Rcpp::List RES_OUT;

    std::string res_type = tmp_prs["type"].string_value();

    int polygon_size = tmp_prs["coordinates"].array_items().size();

    if (res_type == "GeometryCollection") {

      RES_OUT = prs.geom_collection_OBJ(tmp_prs, average_coordinates, to_list);}

    else if (res_type == "Feature") {

      if (schema) {

        RES_OUT = prs.feature_OBJ_schema(tmp_prs, average_coordinates, to_list);}                              // use the modified version of 'feature_OBJ' function [ 'feature_OBJ_schema' ], which is not as strict concerning the 'RFC 7946'

      else {

        RES_OUT = prs.feature_OBJ(tmp_prs, flatten_coords, average_coordinates, to_list);                      // setting 'flatten_coords' to TRUE avoids 'properties' member recursive calculation
      }
    }

    else if (res_type == "FeatureCollection") {

      if (schema) {

        RES_OUT = prs.feature_collection_geojson_schema(tmp_prs, average_coordinates, to_list);}               // use the modified version of 'feature_collection_geojson' function [ 'feature_collection_geojson_schema' ], which is not as strict concerning the 'RFC 7946'

      else {

        RES_OUT = prs.feature_collection_geojson(tmp_prs, flatten_coords, average_coordinates, to_list);
      }
    }

    else if (res_type == "Point" || res_type == "LineString" || res_type == "MultiPoint" || (res_type == "Polygon" && polygon_size <= 1)) {

      RES_OUT["type"] = res_type;

      RES_OUT["coordinates"] = prs.geom_OBJ(res_type, tmp_prs, polygon_size, average_coordinates, to_list)["unlist_OBJ"];}      // unlist object

    else if (res_type == "MultiLineString" || res_type == "MultiPolygon" || (res_type == "Polygon" && polygon_size > 1)) {

      RES_OUT["type"] = res_type;

      RES_OUT["coordinates"] = prs.geom_OBJ(res_type, tmp_prs, polygon_size, average_coordinates, to_list);}

    else {

      Rcpp::stop("Give a valid path to a '.geojson' file or a 'GeoJson' character string. Valid GeoJson objects are : 'Point', 'LineString', 'MultiPoint', 'Polygon', 'MultiLineString', 'MultiPolygon', 'GeometryCollection', 'Feature' and 'FeatureCollection' --> helper_geom_objects() function");
    }

    if (average_coordinates && !to_list) {

      RES_OUT["geometry_dump"] = tmp_prs.dump();

      RES_OUT["leaflet_view_coords"] = prs.return_COORDS();
    }

    return RES_OUT;
  }


  ~From_GeoJson_geometries() { }
};




//========================
// Rcpp-exported functions
//========================


//-----------------------
// FROM-GeoJson function
//-----------------------


// geometry-objects [ 'flatten_coords' AND 'average_coordinates' are used in leaflet's "setView()"  ['longitude' and 'latitude'] ]
//

// [[Rcpp::export]]
Rcpp::List export_From_geojson(std::string input_file, bool flatten_coords = false, bool average_coordinates = false, bool to_list = false) {

  From_GeoJson_geometries prs;

  json11::Json tmp_prs;

  if (prs.file_exists(input_file)) {                                                                                     // check if file exists

    tmp_prs = prs.parse_geojson_objects(input_file);}                                                                    // input is a path to a file

  else {

    tmp_prs = prs.parse_geojson_string(input_file);                                                                      // input is a geojson character string
  }

  Rcpp::List RES_OUT = prs.helper_geom_objects(prs, tmp_prs, flatten_coords, average_coordinates, false, to_list);                    // schema = false

  return RES_OUT;
}




// fully recursive extraction of data [ used in 'address_geocoding_nominatim()' AND 'reverse_geocoding_nominatim()' functions ]
//

// [[Rcpp::export]]
SEXP export_From_JSON(std::string input_file) {

  From_GeoJson_geometries prs;

  json11::Json tmp_prs;

  if (prs.file_exists(input_file)) {                        // check if file exists

    tmp_prs = prs.parse_geojson_objects(input_file);}       // input is a path to a file

  else {

    tmp_prs = prs.parse_geojson_string(input_file);         // input is a json character string
  }

  SEXP tmp = prs.recursive_switch(tmp_prs);

  return tmp;
}



// dump a geojson object
//

// [[Rcpp::export]]
std::string dump_geojson(std::string input_data) {

  From_GeoJson_geometries fgj;

  json11::Json tmp_gj = fgj.parse_geojson_objects(input_data);

  return tmp_gj.dump();
}


// FeatureCollection from geojson Feature files
//

// [[Rcpp::export]]
std::string Features_TO_Collection(std::vector<std::string> feat_files_lst,
                                   std::vector<double> bbox_vec,
                                   bool verbose = false) {

  From_GeoJson_geometries prs;

  json11::Json::array feat_col_array;

  for (unsigned int i = 0; i < feat_files_lst.size(); i++) {

    std::string input_file = feat_files_lst[i];

    if (verbose) Rcpp::Rcout << "File '" << input_file << "' will be processed ..." << std::endl;

    json11::Json tmp_prs = prs.parse_geojson_objects(input_file);

    feat_col_array.push_back(tmp_prs);
  }

  json11::Json::object Geom_Coll_OBJ;

  Geom_Coll_OBJ["type"] = "FeatureCollection";

  if (!bbox_vec.empty()) Geom_Coll_OBJ["bbox"] = bbox_vec;                // the 'bbox' member is optional and can not be empty

  Geom_Coll_OBJ["features"] = feat_col_array;

  return json11::Json(Geom_Coll_OBJ).dump();
}



// processes any geometry-object using a one-word-schema  --- appropriate for cases where the property-names do not match (exactly) the 'RFC 7946' specification [ such as in mongodb queries ]
//

// [[Rcpp::export]]
Rcpp::List export_From_geojson_schema(std::string input_file, std::string GEOMETRY_OBJECT_NAME = "", bool average_coordinates = false, bool to_list = false) {

  Rcpp::List RES_ALL;

  From_GeoJson_geometries prs;

  json11::Json tmp_prs;

  if (prs.file_exists(input_file)) {                                                                 // check if file exists

    tmp_prs = prs.parse_geojson_objects(input_file);}                                                // input is a path to a file

  else {

    tmp_prs = prs.parse_geojson_string(input_file);                                                  // input is a geojson character string
  }

  std::string type_col = tmp_prs["type"].string_value();                                             // check initially if the object is a 'Feature' OR a 'Feature-Collection'

  if (type_col == "Point" || type_col == "LineString" || type_col == "MultiPoint" ||

      type_col == "Polygon" || type_col == "GeometryCollection" ||

      type_col == "MultiLineString" || type_col == "MultiPolygon" ||

      type_col == "Feature" || type_col == "FeatureCollection") {

    RES_ALL = prs.helper_geom_objects(prs, tmp_prs, false, average_coordinates, true, to_list);}                  // first check that the .geojson object is not one of 'Point', 'Linestring', etc. [ here use 'schema' = true ]

  else {                                                                                             // otherwise [ if 'GEOMETRY_OBJECT_NAME' != "" ]:

    for (auto& ITEMS : tmp_prs.object_items()) {                                                     // loop over the property-names and if 'GEOMETRY_OBJECT_NAME' exists then use the 'vectorized-armadillo' version, ....

      if (ITEMS.first == GEOMETRY_OBJECT_NAME && !ITEMS.second.is_null()) {                          // an object without a location [ null ] : R's NULL, see 'recursive_switch()'

        json11::Json INNER_ITEM = ITEMS.second;

        Rcpp::List RES_OUT;

        std::string res_type = INNER_ITEM["type"].string_value();

        int polygon_size = INNER_ITEM["coordinates"].array_items().size();

        if (res_type == "GeometryCollection") {

          RES_OUT = prs.geom_collection_OBJ(INNER_ITEM, average_coordinates, to_list);}

        else if (res_type == "Point" || res_type == "LineString" || res_type == "MultiPoint" || (res_type == "Polygon" && polygon_size <= 1)) {

          RES_OUT["type"] = res_type;

          RES_OUT["coordinates"] = prs.geom_OBJ(res_type, INNER_ITEM, polygon_size, average_coordinates, to_list)["unlist_OBJ"];}      // unlist object

        else if (res_type == "MultiLineString" || res_type == "MultiPolygon" || (res_type == "Polygon" && polygon_size > 1)) {

          RES_OUT["type"] = res_type;

          RES_OUT["coordinates"] = prs.geom_OBJ(res_type, INNER_ITEM, polygon_size, average_coordinates, to_list);}

        else {

          Rcpp::stop("Give a valid path to a '.geojson' file or a 'GeoJson' character string. Valid GeoJson objects are : 'Point', 'LineString', 'MultiPoint', 'Polygon', 'MultiLineString', 'MultiPolygon', 'GeometryCollection' --> export_From_geojson_schema() function");
        }

        if (average_coordinates && !to_list) {

          RES_OUT["geometry_dump"] = INNER_ITEM.dump();

          RES_OUT["leaflet_view_coords"] = prs.return_COORDS();
        }

        RES_ALL[ITEMS.first] = RES_OUT;
      }

      else {

        RES_ALL[ITEMS.first] = prs.recursive_switch(ITEMS.second);                           // .... , otherwise [ which means for all other property-names ] do full recursion
      }
    }
  }

  return RES_ALL;
}



//==================================================================================== merge multiple json files to a single file


// returns the paths of files in a folder
// http://www.cplusplus.com/forum/unices/3548/
// (much faster than the base R list.files() function with default settings)

// [[Rcpp::export]]
std::vector<std::string> list_files( const std::string& path, bool full_path = true) {

  std::vector <std::string> result;

  dirent* de;

  DIR* dp;

  errno = 0;

  dp = opendir( path.empty() ? "." : path.c_str() );

  if (dp) {

    while (true) {

      errno = 0;

      de = readdir( dp );

      if (de == NULL) break;

      std::string tmp = std::string( de->d_name );

      int count = std::count_if(tmp.begin(), tmp.end(),[](char c){ return (std::isalnum(c)); });

      if (count > 0) {

        if (full_path) {

          std::string full_str = path + tmp;

          result.push_back( full_str );}

        else {

          result.push_back( tmp );
        }
      }
    }

    closedir( dp );

    std::sort( result.begin(), result.end() );
  }

  return result;
}



// read 'json-files' (or any kind of .txt file) from a directory and append it to an 'output-file'
// [ use concat to specify the position of each appended file ( newline, empty space etc. ) ]
//

// [[Rcpp::export]]
void merge_json(const std::string& input_folder, std::string output_file, std::string concat_delimiter = "\n", bool verbose = false) {

  arma::wall_clock timer;

  if (verbose) {

    timer.tic(); Rprintf("\n");
  }

  std::vector<std::string> all_files = list_files(input_folder, true);        // by default return full-paths

  if (all_files.empty()) {

    Rcpp::stop("the folder is empty");
  }

  std::ofstream out;

  out.open(output_file, std::ios::app);

  if (!out.is_open()) Rcpp::stop("The output file can not be opened for writing: " + output_file);

  for (unsigned int i = 0; i < all_files.size(); i++) {

    std::string data_in;

    std::fstream myfile(all_files[i], std::fstream::in);

    char chs;

    while (myfile >> std::noskipws >> chs) {

      data_in += chs;
    }

    if (i == 0) {

      out << data_in;}

    else {

      out << concat_delimiter + data_in;
    }

    if (verbose) {

      std::string tns = std::to_string(all_files.size());

      const char* in_rpr = "\rnumber of files processed: %2d of ";

      char const* pchar = tns.c_str();

      char * RutaFinal = new char[strlen(in_rpr) + strlen(pchar) + 1];    // concatenation of const char* : https://stackoverflow.com/questions/8487337/how-to-concat-two-const-char
      strcpy(RutaFinal, in_rpr);
      strcat(RutaFinal, pchar);

      Rprintf(RutaFinal, i + 1);
    }
  }

  if (verbose) {

    double n = timer.toc();

    Rprintf("\ttotal.time.in.minutes: %.5f", n / 60.0);
  }

  out.close();

  if (out.fail()) Rcpp::stop("The data could not be written completely to the output file: " + output_file);
}





// This function takes advantage of the 'C-structures' in Rcpp to extract the data type of an object
// ( somehow difficult to do this currenty in C++11 )
// It works the same way as the "typeof_item" function (see 'TO_geojson.cpp' file for more info)
//
// https://raw.githubusercontent.com/PublicaMundi/MappingAPI/master/data/geojson/us-states.json
// Those are C-structures [ http://adv-r.had.co.nz/C-interface.html ]
//

// [[Rcpp::export]]
std::string DATA_TYPE(SEXP sublist) {

  int length_item = LENGTH(sublist);

  std::string res;

  if (length_item == 1) {

    if (TYPEOF(sublist) == REALSXP) {                              // double
      res = "double";
    }
    else if (TYPEOF(sublist) == LGLSXP) {                          // boolean
      res = "boolean";
    }
    else if (TYPEOF(sublist) == STRSXP) {                          // std::string
      res = "string";
    }
    else if (TYPEOF(sublist) == NILSXP) {                          // NULL
      res = "null";
    }
    else if (TYPEOF(sublist) == INTSXP) {                          // integer
      res = "int";
    }
    else if (TYPEOF(sublist) == VECSXP) {                          // list
      res = "list";
    }
    else {
      Rcpp::stop("In case that the object is of length EQUAL to 1 it must be of type 'double', 'boolean', 'string', 'list' or 'null'");
    }
  }
  else {
    if (TYPEOF(sublist) == VECSXP) {
      res = "list";
    }
    else if (TYPEOF(sublist) == REALSXP) {              // normally this is an numeric-vector but matrices and arrays are recognized as such types too
      res = "NUMERIC_matrix_array_vector";
    }
    else if (TYPEOF(sublist) == INTSXP) {               // normally this is an integer-vector but matrices and arrays are recognized as such types too
      res = "INTEGER_matrix_array_vector";
    }
    else {
      Rcpp::stop("In case that the object is of length greater than 1 it must be either an Rcpp::List or a Matrix!");
    }
  }

  return res;
}




// inner function for 'SAVE_R_list_Features_2_FeatureCollection' which gives the text of a number :
// 6 decimals if they are read back as the same number, otherwise the fewest of 15, 16 or 17 significant
// digits that are ( 17 digits are always enough for a double )
//

static std::string number_to_text(double value) {

  std::string text = std::to_string(value);

  for (int digits = 15; digits <= 17 && std::strtod(text.c_str(), nullptr) != value; digits++) {
    char buf[32];
    std::snprintf(buf, sizeof buf, "%.*g", digits, value);
    text = buf;
  }

  return text;
}




// inner function for 'SAVE_R_list_Features_2_FeatureCollection'
// which concatenates the coordinates
//

// [[Rcpp::export]]
std::string inner_coords(Rcpp::List geom_lst, int z, bool polygon_interior = false) {

  Rcpp::NumericMatrix geom_mt = Rcpp::as<Rcpp::NumericMatrix>(geom_lst[z]);             // this matrix will have 2 columns (longitude and latitude)
  std::string geom_str_poly;

  for (int w = 0; w < geom_mt.nrow(); w++) {

    Rcpp::NumericVector tmp_inner = geom_mt.row(w);

    if (tmp_inner.size() != 2) {
      Rcpp::stop("The input data MUST have 2 columns ('latitude' and 'longitude')!");
    }

    double first_item = tmp_inner[0];
    double second_item = tmp_inner[1];

    if (w == 0) {
      if (polygon_interior) {
        geom_str_poly += "[";
      }
      else {
        geom_str_poly += "[[";
      }
    }

    geom_str_poly += "[" + number_to_text(first_item) + "," + number_to_text(second_item) + "]";

    if (w < geom_mt.nrow() - 1) {
      geom_str_poly += ",";
    }
    if (w == geom_mt.nrow() - 1) {
      if (polygon_interior) {
        geom_str_poly += "]";
      }
      else {
        geom_str_poly += "]]";
      }
    }
  }

  return geom_str_poly;
}




// inner function for 'SAVE_R_list_Features_2_FeatureCollection' which
// deals with Polygons with interior rings
//

// [[Rcpp::export]]
std::string Polygon_with_interior_rings(Rcpp::List geom_lst, int i, bool verbose) {

  if (verbose) Rcpp::Rcout << "Input Feature: " << i+1 << "  --  POLYGON with INTERIOR Rings!" << std::endl;
  Rcpp::List Poly_interior = geom_lst;                              // the rings of 1 polygon : the outer ring and then the holes
  std::vector<std::string> all_interiors;
  std::string coords;

  for (unsigned int m = 0; m < Poly_interior.size(); m++) {

    std::string geom_str_poly = inner_coords(Poly_interior, m, true);
    all_interiors.push_back(geom_str_poly);

    if (m != (Poly_interior.size() - 1)) {
      all_interiors.push_back(", ");
    }
  }

  coords += "[";

  for (unsigned int n = 0; n < all_interiors.size(); n++) {
    coords += all_interiors[n];
  }

  coords += "]";

  return coords;
}




// inner functions for 'SAVE_R_list_Features_2_FeatureCollection'
// which check the input before it is written
//

// the text of a JSON string without the surrounding quotes

static std::string escape_string(const std::string& value) {

  std::string quoted = json11::Json(value).dump();

  return quoted.substr(1, quoted.size() - 2);
}


// TRUE if an object of length 1 is NA, NaN or infinite

static bool is_missing_value(SEXP value) {

  if (Rf_length(value) != 1) return false;

  if (TYPEOF(value) == REALSXP) return !R_FINITE(REAL(value)[0]);
  if (TYPEOF(value) == INTSXP) return INTEGER(value)[0] == NA_INTEGER;
  if (TYPEOF(value) == STRSXP) return STRING_ELT(value, 0) == NA_STRING;

  return false;
}


// the properties must have names and no missing values

static void check_properties(Rcpp::List props, int i) {

  if (props.size() == 0) return;

  SEXP nams = Rf_getAttrib(props, R_NamesSymbol);

  if (Rf_isNull(nams)) Rcpp::stop("The 'properties' must be a list with names! Sublist:" + std::to_string(i+1));

  for (int k = 0; k < props.size(); k++) {

    if (is_missing_value(VECTOR_ELT(props, k))) {
      Rcpp::stop("The 'properties' can not include missing or non-finite values (NA, NaN, Inf)! Sublist:" + std::to_string(i+1) + " properties-item:" + std::to_string(k+1) + " name:'" + std::string(CHAR(STRING_ELT(nams, k))) + "'");
    }
  }
}


// the numbers of a ring must be finite

static void check_finite(const Rcpp::NumericMatrix& ring, int i) {

  for (R_xlen_t k = 0; k < ring.size(); k++) {
    if (!R_FINITE(ring[k])) {
      Rcpp::stop("The 'coordinates' can not include missing or non-finite values (NA, NaN, Inf)! Sublist:" + std::to_string(i+1));
    }
  }
}


// each item of a polygon must be a matrix with at least 1 row and with finite numbers

static void check_rings(Rcpp::List rings, int i) {

  if (rings.size() == 0) Rcpp::stop("The 'coordinates' can not include an empty list! Sublist:" + std::to_string(i+1));

  for (int k = 0; k < rings.size(); k++) {

    SEXP ring = VECTOR_ELT(rings, k);

    if (!Rf_isMatrix(ring) || !(TYPEOF(ring) == REALSXP || TYPEOF(ring) == INTSXP || TYPEOF(ring) == LGLSXP)) {
      Rcpp::stop("Each ring of a polygon in the 'coordinates' must be a numeric matrix! Sublist:" + std::to_string(i+1));
    }

    if (Rf_nrows(ring) == 0) Rcpp::stop("The 'coordinates' can not include an empty matrix! Sublist:" + std::to_string(i+1));

    check_finite(Rcpp::as<Rcpp::NumericMatrix>(ring), i);
  }
}


// the 'type' is looked up by name because it can come after the 'coordinates'

static bool is_multipolygon(Rcpp::List geom) {

  if (!geom.containsElementNamed("type")) return false;

  SEXP type_geom = geom["type"];

  if (TYPEOF(type_geom) != STRSXP || Rf_length(type_geom) != 1) return false;

  std::string tmp_type = Rcpp::as<std::string>(type_geom);

  return tmp_type == "MultiPolygon" || tmp_type == "MULTIPOLYGON";
}




// This function takes GeoJson Features in form of R lists and write those Features to a 'FeatureCollection'
//

// [[Rcpp::export]]
std::string SAVE_R_list_Features_2_FeatureCollection(Rcpp::List x, std::string path_to_file = "", bool verbose = false) {

  std::vector<std::string> allowed_attributes = {"type", "id", "properties", "geometry"};
  std::sort(allowed_attributes.begin(), allowed_attributes.end());                                // sort both the 'allowed_attributes' and 'input_attrubutes' so that they can be compared
  std::map<int, std::map<std::string, std::string> > OUTER_map;

  for (unsigned int i = 0; i < x.size(); i++) {                                                   // 'x' is a list of 'Features'

    Rcpp::List sublist = x[i];

    Rcpp::CharacterVector nams_sublist;
    if (!Rf_isNull(Rf_getAttrib(sublist, R_NamesSymbol))) nams_sublist = sublist.names();
    std::vector<std::string> input_attrubutes = Rcpp::as<std::vector<std::string> >(nams_sublist);
    std::sort(input_attrubutes.begin(), input_attrubutes.end());
    if (input_attrubutes != allowed_attributes) Rcpp::stop("The input lists / sublists must include the following names: 'type', 'id', 'properties' and 'geometry'!");

    std::map<std::string, std::string> INNER_map;

    for (unsigned int j = 0; j < nams_sublist.size(); j++) {

      std::string inner_name = Rcpp::as<std::string>(nams_sublist[j]);
      SEXP sexp_obj = sublist[inner_name];

      if (verbose) Rcpp::Rcout << "Input Feature: " << i+1 << "  --  Attribute: '" << inner_name << "'" << "  --  Data type: '" << DATA_TYPE(sexp_obj) << "'" << std::endl;

      if (inner_name == "type") {
        if (DATA_TYPE(sexp_obj) == "string") {

          std::string inner_data = sublist[inner_name];

          if (inner_data != "Feature") {
            Rcpp::stop("In case that the name of the input object equals to 'type' then it MUST be a 'Feature' attribute! Sublist:" + std::to_string(i+1) + " type:" + std::to_string(j+1));
          }
          else {
            INNER_map["type"] = "\"type\":\"Feature\"";                                           // add quotes to an std::string [ https://stackoverflow.com/a/12338826/8302386 ]
          }
        }
        else {
          Rcpp::stop("In case that the name of the input object equals to 'type' then it MUST be a character string! Sublist:" + std::to_string(i+1) + " type:" + std::to_string(j+1));
        }
      }
      else if (inner_name == "id") {

        std::string ID;

        if (is_missing_value(sexp_obj)) Rcpp::stop("The 'id' can not be a missing or non-finite value (NA, NaN, Inf)! Sublist:" + std::to_string(i+1));

        if (DATA_TYPE(sexp_obj) == "string") {
          std::string inner_data = sublist[inner_name];
          ID = inner_data;
          INNER_map["id"] = "\"id\":\"" + escape_string(inner_data) + "\"";
        }
        else if (DATA_TYPE(sexp_obj) == "int") {
          int inner_data = sublist[inner_name];
          std::string conv_to_str = std::to_string(inner_data);
          ID = conv_to_str;
          INNER_map["id"] = "\"id\":" + conv_to_str;
        }
        else if (DATA_TYPE(sexp_obj) == "double") {                                               // 'FROM_GeoJson' returns a numeric 'id' as double
          double inner_data = sublist[inner_name];
          char whole_number[32];
          std::snprintf(whole_number, sizeof whole_number, "%.0f", std::abs(inner_data) < 1e15 ? inner_data : 0.0);
          std::string conv_to_str = std::strtod(whole_number, nullptr) == inner_data ? std::string(whole_number) : number_to_text(inner_data);
          ID = conv_to_str;
          INNER_map["id"] = "\"id\":" + conv_to_str;
        }
        else {
          Rcpp::stop("In case that the name of the input object equals to 'id' then it MUST be either a character string OR a number! Sublist:" + std::to_string(i+1) + " id:" + std::to_string(j+1));
        }
        if (verbose) Rcpp::Rcout << "Input Feature: " << i+1 << "  --  'id' attribute-NAME: '" << ID << "'" << std::endl;
      }
      else if (inner_name == "properties") {

        if (DATA_TYPE(sexp_obj) == "list") {

          Rcpp::List inner_props = sublist[inner_name];
          check_properties(inner_props, i);
          SEXP nams_props = Rf_getAttrib(inner_props, R_NamesSymbol);
          std::vector<std::string> props_vec;

          for (int k = 0; k < inner_props.size(); k++) {                     // each item by its position, because a name can appear more than once

            std::string inner_name_props = "\"" + escape_string(CHAR(STRING_ELT(nams_props, k))) + "\":";
            Rcpp::RObject sexp_prop = VECTOR_ELT(inner_props, k);
            if (Rf_isFactor(sexp_prop)) sexp_prop = Rf_asCharacterFactor(sexp_prop);      // the text of a factor and not its code
            std::string tmp_prop;

            if (DATA_TYPE(sexp_prop) == "string") {
              tmp_prop = inner_name_props + "\"" + escape_string(Rcpp::as<std::string>(sexp_prop)) + "\"";
            }
            else if (DATA_TYPE(sexp_prop) == "double") {
              tmp_prop = inner_name_props + number_to_text(Rcpp::as<double>(sexp_prop));
            }
            else if (DATA_TYPE(sexp_prop) == "int") {
              tmp_prop = inner_name_props + std::to_string(Rcpp::as<int>(sexp_prop));
            }
            else {
              Rcpp::stop("In case that the name of the input object equals to 'properties' then each item in 'properties' MUST be of type: 'string', 'double' or 'int'! Sublist:" + std::to_string(i+1) + " properties:" + std::to_string(j+1) + " properties-item:" + std::to_string(k+1));
            }

            if (k != inner_props.size() - 1) {                               // add trailing comma except for the last item
              tmp_prop += ", ";
            }
            props_vec.push_back(tmp_prop);
          }

          std::string props_out = "{";
          for (unsigned int t = 0; t < props_vec.size(); t++) {
            props_out += props_vec[t];
          }
          props_out += "}";
          INNER_map["properties"] = "\"properties\":" + props_out;
        }
        else {
          Rcpp::stop("In case that the name of the input object equals to 'properties' then it MUST be a list object! Sublist:" + std::to_string(i+1) + " properties:" + std::to_string(j+1));
        }
      }
      else if (inner_name == "geometry") {

        std::string type_geom;
        std::string coords;

        if (DATA_TYPE(sexp_obj) == "list") {
          Rcpp::List inner_geom = sublist[inner_name];
          Rcpp::CharacterVector nams_geom;
          if (!Rf_isNull(Rf_getAttrib(inner_geom, R_NamesSymbol))) nams_geom = inner_geom.names();

          for (unsigned int s = 0; s < nams_geom.size(); s++) {

            std::string inner_name_geom = Rcpp::as<std::string>(nams_geom[s]);
            SEXP sexp_geom = inner_geom[inner_name_geom];

            if (nams_geom[s] == "type") {
              std::string tmp_geom_type = inner_geom[inner_name_geom];

              if (DATA_TYPE(sexp_geom) == "string") {                       // account for all cases: 'Polygon', 'POLYGON', 'MultiPolygon', 'MULTIPOLYGON'
                if (tmp_geom_type == "Polygon") {
                  type_geom = "\"type\":\"Polygon\"";
                }
                else if (tmp_geom_type == "POLYGON") {
                  type_geom = "\"type\":\"POLYGON\"";
                }
                else if (tmp_geom_type == "MultiPolygon") {
                  type_geom = "\"type\":\"MultiPolygon\"";
                }
                else if (tmp_geom_type == "MULTIPOLYGON") {
                  type_geom = "\"type\":\"MULTIPOLYGON\"";
                }
                else {
                  Rcpp::stop("In case that the name of the input object equals to 'geometry' then the 'type' MUST be either a 'Polygon' or a 'MultiPolygon'! Sublist:" + std::to_string(i+1) + " geometry:" + std::to_string(j+1));
                }
              }
              else {
                Rcpp::stop("In case that the name of the input object equals to 'geometry' then the 'type' MUST be either a character string! Sublist:" + std::to_string(i+1) + " geometry:" + std::to_string(j+1));
              }
            }
            else if (nams_geom[s] == "coordinates") {

              if (DATA_TYPE(sexp_geom) == "list") {

                Rcpp::List geom_lst = inner_geom[inner_name_geom];

                if (geom_lst.size() == 0) Rcpp::stop("The 'coordinates' can not include an empty list! Sublist:" + std::to_string(i+1));

                if (!is_multipolygon(inner_geom)) {                                                              // 1st. case: a Polygon with Interior rings (such as Countries with enclaves, see South Africa & Lesotho or Italy & (Vatican, San Marino)). Either a list of numeric matrices or a list of length 1 which includes this list.

                  SEXP first_item = geom_lst[0];
                  Rcpp::List rings = (geom_lst.size() == 1 && TYPEOF(first_item) == VECSXP) ? Rcpp::List(first_item) : geom_lst;

                  check_rings(rings, i);
                  coords = Polygon_with_interior_rings(rings, i, verbose);
                }
                else {                                                                                           // 2nd. case: a Multipolygon (a list where each sublist is a numeric matrix or a list of numeric matrices)

                  if (verbose) Rcpp::Rcout << "Input Feature: " << i+1 << "  --  MULTIPOLYGON!!" << std::endl;

                  for (unsigned int z = 0; z < geom_lst.size(); z++) {

                    SEXP sexp_inner_geom = geom_lst[z];

                    std::string geom_str_poly;

                    if (DATA_TYPE(sexp_inner_geom) == "list") {

                      check_rings(sexp_inner_geom, i);
                      geom_str_poly = Polygon_with_interior_rings(sexp_inner_geom, i, verbose);
                    }
                    else if (DATA_TYPE(sexp_inner_geom) == "NUMERIC_matrix_array_vector") {

                      check_rings(Rcpp::List::create(sexp_inner_geom), i);
                      geom_str_poly = inner_coords(geom_lst, z, false);
                    }
                    else {
                      Rcpp::stop("Invalid Geometry object in case of MULTIPOLYGON! It must be either of type 'list' or 'numeric matrix'!");
                    }

                    if (z == 0) {
                      coords += "[";
                    }
                    if (z != geom_lst.size() - 1) {
                      coords += geom_str_poly + ",";
                    }
                    else {
                      coords += geom_str_poly;
                    }
                    if (z == geom_lst.size() - 1) {
                      coords += "]";
                    }
                  }
                }
              }
              else if (DATA_TYPE(sexp_geom) == "NUMERIC_matrix_array_vector") {

                if (verbose) Rcpp::Rcout << "Input Feature: " << i+1 << "  --  POLYGON WITHOUT INTERIOR Rings!" << std::endl;

                Rcpp::NumericMatrix geom_mt_single = Rcpp::as<Rcpp::NumericMatrix>(inner_geom[inner_name_geom]);             // this matrix will have 2 columns (longitude and latitude)
                std::string geom_str_poly_single;

                check_finite(geom_mt_single, i);

                for (int w1 = 0; w1 < geom_mt_single.nrow(); w1++) {

                  Rcpp::NumericVector tmp_inner = geom_mt_single.row(w1);

                  if (tmp_inner.size() != 2) {
                    Rcpp::stop("The input data MUST have 2 columns ('latitude' and 'longitude')!");
                  }

                  double first_item1 = tmp_inner[0];
                  double second_item1 = tmp_inner[1];

                  if (w1 == 0) {
                    coords += "[[";
                  }

                  coords += "[" + number_to_text(first_item1) + "," + number_to_text(second_item1) + "]";

                  if (w1 < geom_mt_single.nrow() - 1) {
                    coords += ",";
                  }
                  if (w1 == geom_mt_single.nrow() - 1) {
                    coords += "]]";
                  }
                }

                if (is_multipolygon(inner_geom) && geom_mt_single.nrow() > 0) coords = "[" + coords + "]";                   // a MultiPolygon has 1 level more than a Polygon
              }
              else {
                Rcpp::stop("In case that the name of the input object equals to 'geometry' then the 'coordinates' attribute MUST be either a list OR a NUMERIC matrix (of type double because the coordinates are normally latitudes and longitudes)! Sublist:" + std::to_string(i+1) + " geometry:" + std::to_string(j+1));
              }
            }
            else {
              Rcpp::stop("In case that the name of the input object equals to 'geometry' then it MUST be a list object! Sublist:" + std::to_string(i+1) + " geometry:" + std::to_string(j+1));
            }
          }
        }
        else {
          Rcpp::stop("In case that the name of the input object equals to 'geometry' then it MUST be a list object! Sublist:" + std::to_string(i+1) + " geometry:" + std::to_string(j+1));
        }

        if (type_geom.empty() || coords.empty()) Rcpp::stop("The 'geometry' must include the 'type' and the 'coordinates' (with at least 1 row)! Sublist:" + std::to_string(i+1));

        INNER_map["geometry"] = "\"geometry\":{" + type_geom + ", \"coordinates\":" + coords + "}";
      }
    }

    OUTER_map[i] = INNER_map;
  }

  std::string feature_collection_str = "{\"type\":\"FeatureCollection\",\"features\":[\n";

  for(unsigned int iter = 0; iter < OUTER_map.size(); iter++) {

    std::map<std::string, std::string> this_map = OUTER_map[iter];

    std::string this_inner_map = "{";

    unsigned int count = 0;

    for(auto iter_in : this_map) {

      if (count < this_map.size() - 1) {
        this_inner_map += iter_in.second + ", ";
      }
      else {
        this_inner_map += iter_in.second;
      }
      count += 1;
    }

    this_inner_map += "}";

    if (iter != OUTER_map.size() - 1) {
      this_inner_map += ",\n";
    }

    feature_collection_str += this_inner_map;
  }

  feature_collection_str += "]}";


  if (path_to_file != "") {

    std::ofstream out(path_to_file);
    if (!out.is_open()) Rcpp::stop("The output file can not be opened for writing: " + path_to_file);
    out << feature_collection_str;
    out.close();
    if (out.fail()) Rcpp::stop("The data could not be written completely to the output file: " + path_to_file);
  }

  return feature_collection_str;
}


