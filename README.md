
[![R-CMD-check](https://github.com/mlampros/geojsonR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/mlampros/geojsonR/actions/workflows/R-CMD-check.yaml)
[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/geojsonR)](https://CRAN.R-project.org/package=geojsonR)
[![Downloads](https://cranlogs.r-pkg.org/badges/grand-total/geojsonR?color=blue)](https://www.r-pkg.org/pkg/geojsonR)


## geojsonR
<br>

The **geojsonR** package includes functions for processing [GeoJson objects](https://en.wikipedia.org/wiki/GeoJSON) relying on [RFC 7946](https://datatracker.ietf.org/doc/html/rfc7946). The geojson encoding is based on [json11](https://github.com/dropbox/json11), a tiny JSON library for C++11. Furthermore, the source code is exported in R through the *Rcpp* and *RcppArmadillo* packages. More details on the functionality of geojsonR can be found in the [blog-post](https://mlampros.github.io/2017/03/29/geojsonR_package/) and in the [package Vignette](https://mlampros.github.io/geojsonR/articles/the_geojsonR_package.html).
<br><br>

To install the package from CRAN use, 

```R

install.packages("geojsonR")


```
<br>

and to download the latest version from Github use the *install_github* function of the *remotes* package,
<br><br>

```R

remotes::install_github('mlampros/geojsonR')


```
<br>

Use the following link to report bugs/issues,
<br><br>

[https://github.com/mlampros/geojsonR/issues](https://github.com/mlampros/geojsonR/issues)

<br>

### **Citation:**

If you use the code of this repository in your paper or research please cite both **geojsonR** and the **original articles / software** `https://CRAN.R-project.org/package=geojsonR`:

<br>

```R
@Manual{,
  title = {{geojsonR}: A GeoJson Processing Toolkit},
  author = {Lampros Mouselimis},
  year = {2027},
  note = {R package version 1.1.3},
  url = {https://CRAN.R-project.org/package=geojsonR},
}
```

<br>
