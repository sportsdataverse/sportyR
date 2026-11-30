
<!-- README.md is generated from README.Rmd. Please edit that file -->

# **sportyR** <a href='https://sportyR.sportsdataverse.org/'><img alt="sportyR hex logo" src="https://raw.githubusercontent.com/sportsdataverse/sportyR/main/logos/sportyr-logo-hex.png" align="right" width="120"/></a>

<!-- badges: start -->

[![CRAN version](https://img.shields.io/badge/dynamic/json?style=for-the-badge&color=success&label=CRAN%20version&prefix=v&query=%24.Version&url=https%3A%2F%2Fcrandb.r-pkg.org%2FsportyR)](https://CRAN.R-project.org/package=sportyR)
[![CRAN downloads](https://img.shields.io/badge/dynamic/json?style=for-the-badge&color=success&label=Downloads&query=%24%5B0%5D.downloads&url=https%3A%2F%2Fcranlogs.r-pkg.org%2Fdownloads%2Ftotal%2F2021-10-26%3Alast-day%2FsportyR)](https://CRAN.R-project.org/package=sportyR)
[![R-universe](https://img.shields.io/badge/dynamic/json?style=for-the-badge&color=success&label=r-universe&prefix=v&query=%24.Version&url=https%3A%2F%2Fsportsdataverse.r-universe.dev%2Fapi%2Fpackages%2FsportyR)](https://sportsdataverse.r-universe.dev/sportyR)
[![Version-Number](https://img.shields.io/github/r-package/v/sportsdataverse/sportyR?label=sportyR&logo=R&style=for-the-badge)](https://github.com/sportsdataverse/sportyR/)
[![R-CMD-check](https://img.shields.io/github/actions/workflow/status/sportsdataverse/sportyR/R-CMD-check.yaml?branch=main&label=R-CMD-Check&logo=R&logoColor=white&style=for-the-badge)](https://github.com/sportsdataverse/sportyR/actions/workflows/R-CMD-check.yaml)
[![Codecov](https://img.shields.io/codecov/c/github/sportsdataverse/sportyR?logo=codecov&style=for-the-badge)](https://app.codecov.io/gh/sportsdataverse/sportyR)
[![pkgdown](https://img.shields.io/github/actions/workflow/status/sportsdataverse/sportyR/pkgdown.yaml?branch=main&label=pkgdown&logo=github&style=for-the-badge)](https://github.com/sportsdataverse/sportyR/actions/workflows/pkgdown.yaml)
[![Lifecycle: stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg?style=for-the-badge&logo=github)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![License: GPL (>= 3)](https://img.shields.io/badge/License-GPL%20%28%3E%3D%203%29-blue.svg?style=for-the-badge)](https://www.gnu.org/licenses/gpl-3.0.html)
[![Contributors](https://img.shields.io/github/contributors/sportsdataverse/sportyR?style=for-the-badge)](https://github.com/sportsdataverse/sportyR/graphs/contributors)
[![GitHub stars](https://img.shields.io/github/stars/sportsdataverse/sportyR?style=for-the-badge&logo=github)](https://github.com/sportsdataverse/sportyR)
[![X Follow](https://img.shields.io/twitter/follow/SportsDataverse?color=blue&label=%40SportsDataverse&logo=x&style=for-the-badge)](https://x.com/SportsDataverse)
[![X Follow](https://img.shields.io/twitter/follow/sportyR_pkg?color=blue&label=%40sportyR_pkg&logo=x&style=for-the-badge)](https://x.com/sportyR_pkg)
[![PyPI sportypy](https://img.shields.io/pypi/v/sportypy?label=PyPI%20sportypy&logo=pypi&logoColor=white&style=for-the-badge&color=success)](https://pypi.org/project/sportypy/)
[![npm sporty](https://img.shields.io/npm/v/@sportsdataverse/sporty?label=npm%20sporty&logo=npm&style=for-the-badge&color=success)](https://www.npmjs.com/package/@sportsdataverse/sporty)

<!-- badges: end -->

As the field of sports analytics evolve, there’s a growing need for
methods to both track and visualize players throughout the game. This
package aims to make this easy regardless of sport needed to be plotted.

This repository contains code necessary to draw scale versions of
playing surfaces to visualize play-by-play data for baseball,
basketball, curling, flag football, football, hockey, lacrosse, soccer,
softball, tennis, and volleyball in **R**. For the **Python** version of this
package, click [here](https://github.com/sportsdataverse/sportypy). For
the **JavaScript / TypeScript** version, see
[`@sportsdataverse/sporty`](https://www.npmjs.com/package/@sportsdataverse/sporty)
([docs](https://plot.sportsdataverse.org/guides/surfaces),
[GitHub](https://github.com/sportsdataverse/sdvplot-js)).

## **Installation**

The most recent release of `sportyR` is available on
[CRAN](https://CRAN.R-project.org/package=sportyR), and it can be
installed directly via:

``` r
# Install released version from CRAN
install.packages("sportyR")
```

The latest build can also be installed from
[R-universe](https://sportsdataverse.r-universe.dev/sportyR) with:

```r
install.packages("sportyR", repos = c("https://sportsdataverse.r-universe.dev", getOption("repos")))
```

The development version of `sportyR` can be installed from
[GitHub](https://github.com/sportsdataverse/sportyR) with:

``` r
# Install development version from GitHub
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("sportsdataverse/sportyR")
# or, with remotes:
# if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
# remotes::install_github("sportsdataverse/sportyR")
```

Once the library is installed, be sure to load it into the working
environment.

``` r
# Required to use package
library(sportyR)
```

## **Quick start**

Every surface is one `geom_{sport}()` call that returns a `ggplot2`
object, ready for your data layers:

```r
library(sportyR)

# A full NBA court in TV view
geom_basketball("nba")

# Only the red zone of an NFL field
geom_football("nfl", display_range = "red zone")

# Check whether a league can be plotted
cani_plot_league("NHL")
```

The sections below cover the shared arguments, display ranges and units.

## **Plotting Functions**

All plotting functions in this library are named as `geom_{sport}()`,
and take the following arguments:

  - `league`: the league code for the sport. In all functions, this will
    ***NOT*** have a default value. The supplied league is
    **case-insensitive**. Future iterations of this package may allow
    the full league name to be supplied if desired (e.g. `league =
    'National Basketball Associaton'` instead of `league = 'NBA'`), but
    this feature is not currently available.

  - `display_range`: This automatically “zooms” in on the area of the
    plot you’re interested in. Valid ranges here vary by sport, but can
    be found by calling `?geom_{sport}` and reading about the display
    ranges

  - `x_trans` and `y_trans`: By default, the origin of the coordinate
    system *always* lies at the center of the plot. For example,
    `(0, 0)` on a basketball court lies along the division line and on
    the line that connects the center of each basket. If you want to
    shift the origin (and therefore the entire plot), use `x_trans` and
    `y_trans` to do so

  - `{surface_type}_updates`: A list of updates to the parameters that
    define the surface. I’ll demo how to use this to change a hockey
    rink in a different vignette, but I’ll call this out here

  - `color_updates`: A list that contains updates to the features’
    colors on the plot. These are named by what the feature is, using
    `snake_case` to specify the names. To get the list of color names
    you can change, try running `cani_color_league_features()` with your
    desired league

  - `rotation`: An angle (in degrees) that you’d like to rotate the plot
    by, where positive angles rotate counterclockwise

  - `xlims` and `ylims`: Any limits you’d like to put on the plot in the
    x and y direction. These will overwrite anything set by the
    `display_range` parameter

  - `{surface}_units`: If your data is in units that are different than
    how the rule book of the league specifies the units (e.g. you’ve got
    NHL data in inches, but the rule book describes the rink in feet),
    change this parameter to match the units you’ve got your data in.
    You’re welcome to change the units of the data as well, but this is
    provided for convenience

## **TV View and Display Ranges**

### TV View

All of the `geom_{sport}()` functions, by default, will draw the surface
in what can be considered “TV view”, or the way that the surface would
typically be displayed on a television broadcast. This typically means
the action moves from left to right across the screen (a basketball game
that has the baskets on the left and right end of the court). As
mentioned above, it is possible to change this to be in any orientation
through the `rotation` parameter to each `geom_{sport}()` function.

There are a few exceptions to this:

  - `geom_baseball()` is displayed from the high-home view by default,
    as baseball coordinates typically have the `+y` axis extending from
    the back tip of home plate towards center field

  - `geom_softball()` is also displayed from the high-home view by
    default, following the same coordinate convention as
    `geom_baseball()`

  - `geom_tennis()` is displayed with the court diagrammed from the
    perspective of the chair umpire

### Display Ranges

Related to the idea of custom displays of the plot is the concept of the
`display_range` parameter in the `geom_{sport}()` function. This is
unique to each sport, but globally supported across the package. This
parameter allows the specification of a designated region of the surface
to display. As an example, if you’re trying to limit the analysis of NFL
data to being inside of the red zone, you may want to do something
similar to the following:

``` r
# Display only the red zone of the football field
geom_football("nfl", display_range = "red zone")
```

<img src="man/figures/README-readme-display-range-demo-1.png" alt="The red zone of an NFL field, from the 20-yard line to the back of the end zone" width="100%" />

Another use case would be to make the data you’re viewing easier to see.
Say you wanted to look at curling data, but only cared about stone
positions in the house (and not the path as to how the stones got
there). You might do this:

``` r
# Display only the house on a curling sheet
geom_curling("wcf", display_range = "house")
```

<img src="man/figures/README-readme-display-range-curling-demo-1.png" alt="The house at one end of a WCF curling sheet: the rings around the button" width="100%" />

## **Plot Units**

Each plot function has a standardized unit of measure in which the plot
is created, and is standardized by the primary units specified in their
respective rule books. They are as follows (and any explanation is in
parentheses):

|     Sport     |                    League                     | Primary Plotting Unit |
|:-------------:|:---------------------------------------------:|:---------------------:|
|   Baseball    |                 Little League                 |         `ft`          |
|   Baseball    |                     MiLB                      |         `ft`          |
|   Baseball    |                      MLB                      |         `ft`          |
|   Baseball    |                     NCAA                      |         `ft`          |
|   Baseball    |              NFHS (High School)               |         `ft`          |
|   Baseball    |                     Pony                      |         `ft`          |
|  Basketball   |                     FIBA                      |          `m`          |
|  Basketball   |                      NBA                      |         `ft`          |
|  Basketball   |                 NBA G League                  |         `ft`          |
|  Basketball   |                     NCAA                      |         `ft`          |
|  Basketball   |                     NFHS                      |         `ft`          |
|  Basketball   |                     WNBA                      |         `ft`          |
|    Curling    |        WCF (World Curling Federation)         |         `ft`          |
| Flag Football |                 IFAF (5 on 5)                 |         `yd`          |
| Flag Football |                 IFAF (7 on 7)                 |         `yd`          |
| Flag Football |   NFHS Diagram 1 (High School, 80 x 40 yd)    |         `yd`          |
| Flag Football |   NFHS Diagram 2 (High School, 100 x 40 yd)   |         `yd`          |
| Flag Football | NFHS Diagram 3 (High School, 100 x 53 1/3 yd) |         `yd`          |
| Flag Football | NFHS Diagram 4 (High School, 80 x 53 1/3 yd)  |         `yd`          |
| Flag Football |                   NFL FLAG                    |         `yd`          |
|   Football    |                      CFL                      |         `yd`          |
|   Football    |                     NCAA                      |         `yd`          |
|   Football    |       NFHS11 (High School, 11 players)        |         `yd`          |
|   Football    |        NFHS6 (High School, 6 players)         |         `yd`          |
|   Football    |        NFHS8 (High School, 8 players)         |         `yd`          |
|   Football    |        NFHS9 (High School, 9 players)         |         `yd`          |
|   Football    |                      NFL                      |         `yd`          |
|    Hockey     |                      AHL                      |         `ft`          |
|    Hockey     |                     ECHL                      |         `ft`          |
|    Hockey     |                     IIHF                      |          `m`          |
|    Hockey     |                     NCAA                      |         `ft`          |
|    Hockey     |                      NHL                      |         `ft`          |
|    Hockey     |                     NWHL                      |         `ft`          |
|    Hockey     |                      OHL                      |         `ft`          |
|    Hockey     |                      PHF                      |         `ft`          |
|    Hockey     |                     PWHL                      |         `ft`          |
|    Hockey     |                     QMJHL                     |         `ft`          |
|    Hockey     |                     USHL                      |         `ft`          |
|   Lacrosse    |                     NCAAM                     |         `yd`          |
|   Lacrosse    |                     NCAAW                     |          `m`          |
|   Lacrosse    |                      NLL                      |         `ft`          |
|   Lacrosse    |                      PLL                      |         `yd`          |
|   Lacrosse    |                   USA Men's                   |         `yd`          |
|   Lacrosse    |                  USA Women's                  |          `m`          |
|   Lacrosse    |                World Lacrosse                 |         `ft`          |
|    Soccer     |                      EPL                      |          `m`          |
|    Soccer     |                     FIFA                      |          `m`          |
|    Soccer     |                      MLS                      |         `yd`          |
|    Soccer     |                     NCAA                      |         `yd`          |
|    Soccer     |                     NWSL                      |         `yd`          |
|   Softball    |                     NCAA                      |         `ft`          |
|    Tennis     |                      ATP                      |         `ft`          |
|    Tennis     |                      ITA                      |         `ft`          |
|    Tennis     |                      ITF                      |         `ft`          |
|    Tennis     |                     NCAA                      |         `ft`          |
|    Tennis     |                     USTA                      |         `ft`          |
|    Tennis     |                      WTA                      |         `ft`          |
|  Volleyball   |                     FIVB                      |          `m`          |
|  Volleyball   |                     NCAA                      |          `m`          |
|  Volleyball   |                USA Volleyball                 |          `m`          |

However, since the data that is supplied may come in various units of
measure, the plots are able to be generated in the data’s units. This is
done via the `unit` argument in `geom_{sport}()`. The features
themselves will look visually identical, but the underlying coordinate
grid will change.

Additionally, the `convert_units()` function can be called on a data
frame to convert from the data’s arguments to the plot’s. For example,
if soccer data is given in yards, but is desirable to be plotted in
meters, calling `convert_units(tracking_data, 'yd', 'm',
conversion_columns = c('x', 'y'))` will convert the x and y coordinates
from yards to meters.

As mentioned [above](#plotting-functions), the `geom_{sport}()` family
of functions allow for rotations of surfaces via the `rotation`
argument. To make this easy, `sportyR` also allows for the rotation of
data frames’ coordinates ***so long as they contain an*** `x` ***and***
`y` ***column*** via the `rotate_coords()` function. Reflection is also
possible through `reflect()`.

## **Surface Examples**

Most playing surfaces are standard in size, so they can be rendered via
a call to the proper `geom_{sport}()` function like so:

``` r
# Draw a basic MLB infield plot
geom_baseball("mlb", display_range = "infield")
```

<img src="man/figures/README-readme-mlb-example-1.png" alt="The infield of an MLB baseball field: the diamond, bases, pitcher's mound and infield dirt" width="100%" />

``` r
# Create a 100m by 75m FIFA pitch
geom_soccer(
  "fifa",
  pitch_updates = list(
    pitch_length = 100,
    pitch_width = 75
  )
)
```

<img src="man/figures/README-readme-fifa-example-1.png" alt="A full FIFA soccer pitch, 100 m long and 75 m wide" width="100%" />

It’s also possible to plot partial surfaces and rotated surfaces:

``` r
# Draw half of a rotated NBA court
geom_basketball("nba", display_range = "offense", rotation = 270)
```

<img src="man/figures/README-readme-nhl-example-1.png" alt="The offensive half of an NBA basketball court, rotated 270 degrees so the basket is at the bottom" width="100%" />

## **Documentation**

The [**`sportyR`** documentation website](https://sportyR.sportsdataverse.org/) has the
[function reference](https://sportyR.sportsdataverse.org/reference/index.html) and these articles:

- [Getting Started](https://sportyR.sportsdataverse.org/articles/sportyR.html)
- [Customizing Plots](https://sportyR.sportsdataverse.org/articles/customize-plot.html)
- [Plotting Tracking Data](https://sportyR.sportsdataverse.org/articles/plotting-tracking-data.html)
- [Animating Tracking Data](https://sportyR.sportsdataverse.org/articles/animating-tracking-data.html)

Release notes are in the [NEWS](https://sportyR.sportsdataverse.org/news/index.html).

## **Companion packages**

- [**`sportypy`**](https://sportypy.sportsdataverse.org/) is the Python
  version of `sportyR`.
- [**`@sportsdataverse/sporty`**](https://plot.sportsdataverse.org/guides/surfaces)
  draws the same surfaces in JavaScript / TypeScript.
- [**`sdvplotR`**](https://sdvplotR.sportsdataverse.org/) paints
  `sportyR` surfaces in a team's colors and adds team logos.

## **The SportsDataverse**

[**`sportyR`**](https://sportyR.sportsdataverse.org/) is part of the [SportsDataverse](https://sportsdataverse.org/), a set of
open-source packages for sports data.

| Package | Sport / Scope |
|---|---|
| [**cfbfastR**](https://cfbfastR.sportsdataverse.org/) | College football |
| [**hoopR**](https://hoopR.sportsdataverse.org/) | Men's basketball (NBA and NCAA) |
| [**wehoop**](https://wehoop.sportsdataverse.org/) | Women's basketball (WNBA and NCAA) |
| [**fastRhockey**](https://fastRhockey.sportsdataverse.org/) | Hockey (NHL and PWHL) |
| [**baseballr**](https://billpetti.github.io/baseballr/) | Baseball (MLB, MiLB, NCAA) |
| [**softballR**](https://github.com/sportsdataverse/softballR) | College softball |
| [**oddsapiR**](https://oddsapiR.sportsdataverse.org/) | Sports betting odds |
| [**recruitR**](https://recruitR.sportsdataverse.org/) | College football recruiting |
| [**usfootballR**](https://usfootballR.sportsdataverse.org/) | US soccer |
| [**cfbseedR**](https://cfbseedR.sportsdataverse.org/) · [**cfb4th**](https://cfb4th.sportsdataverse.org/) | CFB playoff simulation · fourth-down decisions |
| [**cfbplotR**](https://cfbplotR.sportsdataverse.org/) · [**sdvplotR**](https://sdvplotR.sportsdataverse.org/) · [**sportyR**](https://sportyR.sportsdataverse.org/) | Logos, colors, tables · playing surfaces |
| [**sportsdataverse-R**](https://r.sportsdataverse.org/) | Umbrella R metapackage |
| [**sportsdataverse-py**](https://py.sportsdataverse.org/) · [**sportsdataverse.js**](https://js.sportsdataverse.org/) | Python and Node.js |

See the full ecosystem at [sportsdataverse.org](https://sportsdataverse.org/).

## **Follow the [SportsDataverse](https://x.com/SportsDataverse) on X and star this repo**

[![X Follow](https://img.shields.io/twitter/follow/SportsDataverse?color=blue&label=%40SportsDataverse&logo=x&style=for-the-badge)](https://x.com/SportsDataverse)

[![X Follow](https://img.shields.io/twitter/follow/sportyR_pkg?color=blue&label=%40sportyR_pkg&logo=x&style=for-the-badge)](https://x.com/sportyR_pkg)

[![GitHub stars](https://img.shields.io/github/stars/sportsdataverse/sportyR.svg?color=eee&logo=github&style=for-the-badge&label=Star%20sportyR&maxAge=2592000)](https://github.com/sportsdataverse/sportyR)

<a href="https://github.com/sportsdataverse/sportyR">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="https://raw.githubusercontent.com/sportsdataverse/sportyR/star-history/star-history-dark.svg">
    <img alt="Star history of sportsdataverse/sportyR" src="https://raw.githubusercontent.com/sportsdataverse/sportyR/star-history/star-history.png" width="600">
  </picture>
</a>

## **Our Authors**

- [Ross Drucker](https://github.com/rossdrucker)
  <a href="https://orcid.org/0000-0002-0688-0235" target="orcid.widget" aria-label="ORCID"><img src="https://orcid.org/sites/default/files/images/orcid_16x16.png" alt="ORCID logo" style="width:1em;margin-right:.5em;"/></a><br>
  <a href="https://github.com/rossdrucker" target="_blank"><img src="https://img.shields.io/github/followers/rossdrucker?color=eee&amp;logo=Github&amp;style=for-the-badge" alt="@rossdrucker"/></a>

## **Contributions**

### League Office

The package maintainers and functional engineers

  - [Ross Drucker](https://github.com/rossdrucker) - `sportyR`
    Commissioner

### General Managers

Contribute by adding a new sport and become its general manager. Current
general managers (and their sports) are:

  - [Ross Drucker](https://github.com/rossdrucker) - Baseball
  - [Ross Drucker](https://github.com/rossdrucker) - Basketball
  - [Ross Drucker](https://github.com/rossdrucker) - Curling
  - [Ross Drucker](https://github.com/rossdrucker) - Flag Football
  - [Ross Drucker](https://github.com/rossdrucker) - Football
  - [Ross Drucker](https://github.com/rossdrucker) - Hockey
  - [Ross Drucker](https://github.com/rossdrucker) - Lacrosse
  - [Ross Drucker](https://github.com/rossdrucker) - Soccer
  - [Billy Fryer](https://github.com/wwfryer) - Softball
  - [Ross Drucker](https://github.com/rossdrucker) - Tennis
  - [Ross Drucker](https://github.com/rossdrucker) - Volleyball

### Coaching Staffs

Notice something for a sport that already exists, but isn’t quite right?
Join that sport’s coaching staff\!

### Scout Team

By regularly reporting issues, making very slight modifications, fixing
typos, or just helping others navigate their own issues, you’re able to
join the Scout Team\!

## **Special Thanks**

### Acknowledgements

Much of the underling code structure in `sportyR`, beginning with
`v2.0.0`, was influenced by [The
Bucketless](https://github.com/the-bucketless)’s work on the
[hockey\_rink](https://github.com/the-bucketless/hockey_rink) package
for Python.

### `sportyR`tist

The `sportyR` logo was created by Lindsey Kelso. Check her out on
[Instagram](https://www.instagram.com/kelsokreationsbylindsey)\!

<!-- cheatsheet-section -->

## **Cheat sheet**

A printable one-page reference for `sportyR` — every surface function
and the arguments that shape it — is available as a free PDF:

📄 **[Download the sportyR cheat sheet
(PDF)](https://sportsdataverse.org/cheatsheets/sportyR.pdf)**

Light and dark, US Letter landscape. Every SportsDataverse package has
one — browse them all at
**[sportsdataverse.org/cheatsheets](https://sportsdataverse.org/cheatsheets)**.

## **Code of Conduct**

Please note that the sportyR project is released with a [Contributor Code of Conduct](https://github.com/sportsdataverse/sportyR/blob/main/CODE-OF-CONDUCT.md).
By contributing to this project, you agree to abide by its terms.

## **Citations**

To cite the `sportyR` R package in publications, use:

``` bibtex
@misc{drucker_sportyR,
  author = {Ross Drucker},
  title = {sportyR: Plot Scaled 'ggplot' Representations of Sports Playing Surfaces.},
  url = {https://sportyR.sportsdataverse.org/},
  doi = {10.32614/CRAN.package.sportyR},
  year = {2020}
}
```

`citation("sportyR")` returns this entry with the installed version
number attached.

## **License**

`sportyR` is released under the [GPL (>= 3) License](https://www.gnu.org/licenses/gpl-3.0.html).
