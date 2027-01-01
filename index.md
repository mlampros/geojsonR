## geojsonR

  

The **geojsonR** package includes functions for processing [GeoJson
objects](https://en.wikipedia.org/wiki/GeoJSON) relying on [RFC
7946](https://datatracker.ietf.org/doc/html/rfc7946). The geojson
encoding is based on [json11](https://github.com/dropbox/json11), a tiny
JSON library for C++11. Furthermore, the source code is exported in R
through the *Rcpp* and *RcppArmadillo* packages. More details on the
functionality of geojsonR can be found in the
[blog-post](https://mlampros.github.io/2017/03/29/geojsonR_package/) and
in the [package
Vignette](https://mlampros.github.io/geojsonR/articles/the_geojsonR_package.html).  
  

To install the package from CRAN use,

``` r


install.packages("geojsonR")
```

  

and to download the latest version from Github use the *install_github*
function of the *remotes* package,  
  

``` r


remotes::install_github('mlampros/geojsonR')
```

  

Use the following link to report bugs/issues,  
  

<https://github.com/mlampros/geojsonR/issues>

  

### **Citation:**

If you use the code of this repository in your paper or research please
cite both **geojsonR** and the **original articles / software**
`https://CRAN.R-project.org/package=geojsonR`:

  

``` r
@Manual{,
  title = {{geojsonR}: A GeoJson Processing Toolkit},
  author = {Lampros Mouselimis},
  year = {2027},
  note = {R package version 1.1.3},
  url = {https://CRAN.R-project.org/package=geojsonR},
}
```

  
