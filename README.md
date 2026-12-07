
<!-- README.md is generated from README.Rmd. Please edit that file -->

# nmfspalette <a href={https:://nmfs-ost.github.io/nmfspalette}><img src="man/figures/logo.png" alt="logo with an image of a fish in multiple palette colors" align="right" width="139" height="139"/>

<!-- badges: start -->

[![call-r-cmd-check](https://github.com/nmfs-ost/nmfspalette/actions/workflows/call-r-cmd-check.yml/badge.svg)](https://github.com/nmfs-ost/nmfspalette/actions/workflows/call-r-cmd-check.yml)

[![coverage](https://img.shields.io/endpoint?url=https://raw.githubusercontent.com/nmfs-ost/nmfspalette/refs/heads/badges/coverage-badge.json)](https://github.com/nmfs-ost/nmfspalette/tree/badges)

<!-- badges: end -->

An R color palette for `{ggplot2}` using NOAA Fisheries branding colors.

`{nmfspalette}` implements these
[steps](https://drsimonj.svbtle.com/creating-corporate-colour-palettes-for-ggplot2)
to create a `{ggplot2}` compatible palette according to [NOAA Fisheries
branding](https://drive.google.com/file/d/1lXHmfGWCj6pI_Dr3C-Dwcnf1pXOIOztp/view?usp=sharing)
(NOAA internal only).

## Installation

You can install the development version of nmfspalette from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("nmfs-ost/nmfspalette")
```

To load the package, use:

``` r
library(nmfspalette)
```

## Contributing

We welcome contributions to `{nmfspalette}`. You are welcome to make any
changes you would like on a fork and submit a pull request. For more
substantial changes or to create a branch, please contact
<sophie.breitbart@noaa.gov> (NOAA Affiliates only). We ask that all
contributors adhere to The NOAA Fisheries Integrated Toolbox [code of
conduct](https://github.com/nmfs-ost/Resources/blob/main/CONTRIBUTING.md).

## Usage

To learn how to use `nmfspalette`, please check out the [interactive
`learnr` tutorial](https://connect.fisheries.noaa.gov/colors/).

Extract an interpolated color palette from the default “oceans” palette.

You can change the number of colors (10 shown below).

``` r
nmfs_palette("oceans")(10)
#>  [1] "#C6E6F0" "#8CCBE3" "#53B0D7" "#1F95CF" "#0072BB" "#004295" "#002B7B"
#>  [8] "#002467" "#001D55" "#001743"
```

## Theme for `ggplot` objects

**New feature**: With the new `theme_nmfs()` function, you can add a
NMFS-colored theme to your `ggplot` objects! This new theme that applies
NMFS color palettes and theme-related elements (such as label sizes,
borders, axis lines, and more) to a plot.

``` r
library(ggplot2)
ggplot(mtcars, aes(x = mpg, y = disp, color = as.factor(cyl))) +
  geom_point(size = 3) +
  nmfspalette::theme_nmfs(discrete = TRUE, interpolate = TRUE, palette = "crustacean")
```

<img src="man/figures/README-theme_example-1.png" alt="" width="100%" />

## Palettes

Use the `all_nmfs_palettes()` function to see all available palettes.

``` r
all_nmfs_palettes()
```

<img src="man/figures/README-all_pals-1.png" alt="" width="100%" />

Use the `display_nmfs_palette()` function to see a specific palette.

### Main NOAA Fisheries palettes

These palettes contain 4 or 6 colors.

#### oceans

``` r
display_nmfs_palette("oceans", 6)
```

<img src="man/figures/README-displ_oceans-1.png" alt="" width="100%" />

#### waves

``` r
display_nmfs_palette("waves", 4)
```

<img src="man/figures/README-displ_waves-1.png" alt="" width="100%" />

#### seagrass

``` r
display_nmfs_palette("seagrass", 4)
```

<img src="man/figures/README-displ_seagrass-1.png" alt="" width="100%" />

#### urchin

``` r
display_nmfs_palette("urchin", 4)
```

<img src="man/figures/README-displ_urchin-1.png" alt="" width="100%" />

#### crustacean

``` r
display_nmfs_palette("crustacean", 4)
```

<img src="man/figures/README-displ_crustacean-1.png" alt="" width="100%" />

#### coral

``` r
display_nmfs_palette("coral", 4)
```

<img src="man/figures/README-displ_coral-1.png" alt="" width="100%" />

#### regional (discrete)

``` r
display_nmfs_palette("regional", 6)
```

<img src="man/figures/README-displ_regional_web-1.png" alt="" width="100%" />

##### Alternative regional palettes

For some with color vision deficiency (C.V.D.), it may be difficult to
discern the colors in the regional palette. We have provided two
alternative regional palettes, below. *Note*: The alternative palette 1
contains colors that are entirely within the NMFS brand color set;
alternative palette 2 does not. However, the colors in alternative
palette 1 may be less distinguishable for all types of color perception
as opposed to alternative palette 2.

``` r
nmfspalette::display_nmfs_palette("regional_alt1", 6)
```

<img src="man/figures/README-displ_regional_web2-1.png" alt="" width="100%" />

``` r
nmfspalette::display_nmfs_palette("regional_alt2", 6)
```

<img src="man/figures/README-displ_regional_web3-1.png" alt="" width="100%" />

### NOAA Fisheries complementary colors

These 5 palettes contain 4 complementary colors each and are identical
to the main NOAA Fisheries palettes, but some colors have different
names. Check out the [nmfs_cols.R
file](https://github.com/nmfs-ost/nmfspalette/blob/main/R/nmfs_cols.R)
for more information.

### NOAA Fisheries background & tint colors

These palettes contain 4 colors.

#### background sky

``` r
display_nmfs_palette("background_sky", 4)
```

<img src="man/figures/README-displ_background_sky-1.png" alt="" width="100%" />

#### background green

``` r
display_nmfs_palette("background_green", 4)
```

<img src="man/figures/README-displ_background_green-1.png" alt="" width="100%" />

#### background gray

``` r
display_nmfs_palette("background_gray", 4)
```

<img src="man/figures/README-displ_background_gray-1.png" alt="" width="100%" />

### NOAA core colors (Fisheries version)

This palette contains 11 colors.

``` r
display_nmfs_palette("core", 11)
```

<img src="man/figures/README-displ_core-1.png" alt="" width="100%" />

### NOAA alert colors

These palettes contain 4 colors.

#### alert red

``` r
display_nmfs_palette("alert_red", 4)
```

<img src="man/figures/README-displ_alert_red-1.png" alt="" width="100%" />

#### alert orange

``` r
display_nmfs_palette("alert_orange", 4)
```

<img src="man/figures/README-displ_alert_orange-1.png" alt="" width="100%" />

#### alert yellow

``` r
display_nmfs_palette("alert_yellow", 4)
```

<img src="man/figures/README-displ_alert_yellow-1.png" alt="" width="100%" />

#### alert green

``` r
display_nmfs_palette("alert_green", 4)
```

<img src="man/figures/README-displ_alert_green-1.png" alt="" width="100%" />

## Examples

In addition to `nmfs_palette` and `display_nmfs_palette` to get
palettes, you can extract colors by name. Please see the [NOAA Fisheries
Branding
guide](https://drive.google.com/file/d/1lXHmfGWCj6pI_Dr3C-Dwcnf1pXOIOztp/view?usp=sharing)
(NOAA internal only) for color names. Here, for most color names,
underscores are used in place of spaces. Colors defined before 2023 have
no spaces in the color names.

``` r
nmfs_cols("vivid_crustacean")
#> vivid_crustacean 
#>        "#FF8400"
nmfs_cols("processblue")
#> processblue 
#>   "#0085CA"
```

To use the palettes with `{ggplot2}`, the `scale_color_nmfs()` and
`scale_fill_nmfs()` functions are provided. If no argument is given to
`scale_color_nmfs()`, a default (“oceans”) is used:

``` r
library(ggplot2)
p <- ggplot(iris, aes(Sepal.Width, Sepal.Length, color = Species)) +
  geom_point(size = 4) +
  scale_color_nmfs()
p
```

<img src="man/figures/README-default_plot-1.png" alt="" width="100%" />

`scale_fill_nmfs()` does not have a default and therefore requires a
named argument, this is an example using the “crustacean” palette:

``` r
ggplot(faithfuld, aes(waiting, eruptions)) +
  geom_raster(aes(fill = density)) +
  scale_fill_nmfs(palette = "crustacean", discrete = FALSE, reverse = TRUE)
```

<img src="man/figures/README-scale_fill_example-1.png" alt="" width="100%" />

------------------------------------------------------------------------

## NOAA Disclaimer & SI Use Disclosure

This repository is a scientific product and is not official
communication of the National Oceanic and Atmospheric Administration, or
the United States Department of Commerce. All NOAA GitHub project code
is provided on an ‘as is’ basis and the user assumes responsibility for
its use. Any claims against the Department of Commerce or Department of
Commerce bureaus stemming from the use of this GitHub project will be
governed by all applicable Federal laws. Any reference to specific
commercial products, processes, or services by service mark, trademark,
manufacturer, or otherwise, does not constitute or imply their
endorsement, recommendation, or favoring by the Department of Commerce.
The Department of Commerce seal and logo, or the seal and logo of a DOC
bureau, shall not be used in any manner to imply endorsement of any
commercial product or activity by DOC or the United States Government.

Software code created by U.S. Government employees is not subject to
copyright in the United States (17 U.S.C. section 105). The United
States/Department of Commerce reserve all rights to seek and obtain
copyright protection in countries other than the United States for
Software authored in its entirety by the Department of Commerce. To this
end, the Department of Commerce hereby grants to Recipient a
royalty-free, nonexclusive license to use, copy, and create derivative
works of the Software outside of the United States.

The code and writing in this repository was augmented using generative
Super Intelligence (GenSI) such as GitHub Copilot, Claude Code, Gemini,
etc. Qualified NOAA staff verified it for accuracy.

------------------------------------------------------------------------

<a href="https://www.fisheries.noaa.gov/"><img src="man/figures/noaa-fisheries-rgb-2line-horizontal-small.png" alt="NOAA Fisheries" height="75"/>

[U.S. Department of Commerce](https://www.commerce.gov/) \| [National
Oceanographic and Atmospheric Administration](https://www.noaa.gov) \|
[NOAA Fisheries](https://www.fisheries.noaa.gov/)
