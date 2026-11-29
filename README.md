
<!-- README.md is generated from README.Rmd. Please edit that file -->

# CDCAtlas

`CDCAtlas` is an R package for retrieving selected public health
surveillance data from the CDC’s **AtlasPlus** platform.

<!-- badges: start -->
[![R-CMD-check](https://github.com/VagishHemmige/CDCAtlas/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/VagishHemmige/CDCAtlas/actions/workflows/R-CMD-check.yaml)

![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)
![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)
<!-- badges: end -->

## What is the CDC Atlas database?

**AtlasPlus** is an interactive CDC data tool that provides access to
reported data on HIV, sexually transmitted infections, tuberculosis,
viral hepatitis, and selected social determinants of health. It allows
users to explore these data through maps, charts, tables, and
downloadable reports.

This package provides a programmatic interface to selected AtlasPlus
data so that researchers can query, cache, and analyze results directly
in R rather than downloading files from the web interface and cleaning
them up by hand.

<br><br>

<a href="https://www.cdc.gov/nchhstp/about/atlasplus.html?s_cid=bb-od-atlasplus_005" title="NCHHSTP AtlasPlus gives you the power to access data reported to CDC’s National Center for HIV, Viral Hepatitis, STD, and TB Prevention (NCHHSTP). Use HIV, viral hepatitis, STD, TB and Social Determinants of Health Data to create maps, charts, and detailed reports, and analyze trends and patterns."><img src="https://www.cdc.gov/nchhstp/about/images/atlasplus-buttons/AtlasPlus-728x90.jpg" style="max-width:100%; height:auto; border:0px;" alt="NCHHSTP AtlasPlus: CDC's interactive tool for HIV, viral hepatitis, STD, TB and social determinants of health data" /></a>

<br><br>

## What the package does

`CDCAtlas` provides a **polite, cache-aware R client** for selected CDC
**AtlasPlus** endpoints.

AtlasPlus is not a stable, public API, and CDC can change it without
notice. This package aims for safe and respectful usage:

- identifies itself with a custom **User-Agent**
- applies **rate limiting** (at most 5 requests a second)
- **caches responses** on disk to reduce server traffic
- passes on CDC’s own error message when a request fails

It also estimates counts below the county level. CDC publishes many counts
only by county, and suppresses small ones. CDCAtlas can:

- fill in suppressed county counts from the state’s rate
  (`impute_suppressed()`);
- report the cases in each state’s total that no county accounts for
  (`no_county_cases()`);
- share county counts across Census tracts or block groups in proportion to
  their population (`extrapolate_from_county()`).

These are modelled estimates, not CDC data. See [Extrapolation to
tracts](https://vagishhemmige.github.io/CDCAtlas/articles/extrapolation.html)
and [About CDC AtlasPlus
data](https://vagishhemmige.github.io/CDCAtlas/articles/about-atlasplus-data.html).

How the steps fit together, with each function’s options:

[![Flow diagram of the CDCAtlas pipeline. get_atlas() downloads CDC
AtlasPlus county rows. impute_suppressed() fills in rows marked “Data
suppressed” from CDC’s state totals (the state rate); with population =
“acs” it also uses Census ACS populations, and with fit_to =
“county_total” CDC’s unstratified county totals. Its result is county
counts, published or modeled. no_county_cases() subtracts the county
counts from the state totals, giving the cases in no county row by state
and stratum, withheld where that could be one county’s count.
extrapolate_from_county() shares the county counts across tracts or
block groups in proportion to Census ACS populations, with a crosswalk
from 2010 tracts to CDC’s current counties for Connecticut and Alaska
with ACS 2010 to 2019; with no_county = “spread” it also shares the
cases in no county row. It returns modeled tract or block group
estimates and a list of county rows it could not share, with the reason.
Each function’s box lists its options: the default first, then the
alternatives.](man/figures/pipeline.svg)](man/figures/pipeline.svg)

Grey ellipses are public data the functions download. Blue boxes are the
functions, listing each option’s default and, in grey, its alternatives.
Orange notes are results that contain modeled values. Dashed arrows are
used only with the option named on them.

## Installation

You can install the development version of CDCAtlas from
[GitHub](https://github.com/VagishHemmige/CDCAtlas) with:

``` r
# install.packages("remotes")
remotes::install_github("VagishHemmige/CDCAtlas")
```

Census tract and block group estimates (`extrapolate_from_county()`)
also need the tidycensus package (version 1.8.0 or later) and a Census
API key.

## Example

State-level gonorrhea cases and rates for 2022:

``` r
library(CDCAtlas)

gonorrhea_state <- get_atlas(
  disease = "gonorrhea",
  geography = "state",
  year = 2022
)
```

See the [Getting
started](https://vagishhemmige.github.io/CDCAtlas/articles/getting-started.html)
article for more.

## Citing AtlasPlus

Data downloaded with CDCAtlas come from CDC. CDC’s suggested citation
for AtlasPlus is:

> Centers for Disease Control and Prevention. NCHHSTP AtlasPlus.
> <https://www.cdc.gov/nchhstp/about/atlasplus.html>. Accessed \[date\].

Use the date you downloaded the data.
