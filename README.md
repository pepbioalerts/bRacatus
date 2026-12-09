![Project Status: Active – The project has reached a stable, usable state and is being actively developed.](https://www.repostatus.org/badges/latest/active.svg)
[![DOI:10.1111/2041-210X.13629](https://zenodo.org/badge/DOI/10.1111/2041-210X.13629.svg)](https://doi.org/10.1111/2041-210X.13629)

# bRacatus v2.1.0

An R package to estimate the probability of species geographic point occurrence records being native or invasive and correct or erroneous.

## Origin of this repository

**bRacatus was created by Eduardo Arlé and colleagues.** The method, the original
code, the models and the reference data served from the GIFT server are their
work. The original repository is
[EduardoArle/bRacatus](https://github.com/EduardoArle/bRacatus), and the method
is described in:

> Arlé, E., Zizka, A., Keil, P., Winter, M., Essl, F., Knight, T., Weigelt, P.,
> Jiménez-Muñoz, M. & Meyer, C. (2021). bRacatus: A method to estimate the
> accuracy and biogeographical status of georeferenced biological data.
> *Methods in Ecology and Evolution*, 12, 1609–1619.
> [doi:10.1111/2041-210X.13629](https://doi.org/10.1111/2041-210X.13629)

This repository is a fork maintained by
[pepbioalerts](https://github.com/pepbioalerts). It keeps the package working
with current R spatial packages and data sources:

- replaces the retired `raster` and `sp` packages with `terra` and `sf`;
- updates the connection to the GIFT database (API v3.x, taxonomy standardised
  according to the World Checklist of Vascular Plants);
- adds `wcvpRegions()` to build reference regions from the latest release of
  the World Checklist of Vascular Plants (WCVP, Royal Botanic Gardens, Kew).

See [NEWS.md](NEWS.md) for the full list of changes. The method itself is
unchanged. **If you use bRacatus, please cite the original article above.**

## Installation

```r
# Install this fork from GitHub

if (!require("remotes")) {
  install.packages("remotes")
}

remotes::install_github("pepbioalerts/bRacatus")
```

The original package was archived on CRAN in August 2025, so
`install.packages("bRacatus")` no longer installs it.

## Citation

```r
library(bRacatus)
citation("bRacatus")
```

Please cite Arlé et al. (2021),
[doi:10.1111/2041-210X.13629](https://doi.org/10.1111/2041-210X.13629).
If you use `giftRegions()`, `glonafRegions()` or `wcvpRegions()`, please also
cite the corresponding databases (GIFT, GloNAF and WCVP).
