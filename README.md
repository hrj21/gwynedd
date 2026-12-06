
<!-- README.md is generated from README.Rmd. Please edit that file -->

# gwynedd

![](man/figures/lifecycle-experimental.svg)

Welcome to gwynedd, a fantasy role playing game based in R! Your land is
under siege from the imperial army, whose invasion has awakened ancient
and dark creatures. You must survive long enough to defeat the imperial
commander and retake your lands.

gwynedd is inspired by Welsh mythology and folklore and is (very)
loosely inspired by the medieval kingdom and modern day county of
Gwynedd in North-West Wales.

The game is best played in RStudio, with your console and plots panes
expanded to maximum height, with each occupying around 50% of your
screen.

![](man/figures/layout_screenshot.png)

## Installation

You can install the development version of gwynedd from
[GitHub](https://github.com/hrj21/gwynedd) with:

``` r
# install.packages("devtools")
devtools::install_github("hrj21/gwynedd")
```

## Development

The code is organised around a few R6 classes (`Game`, `World`, `Player`, `Enemy`, `Combat`, `Quest`). Game content (the map, enemies, encounter tables, points of interest and flavour text) lives in `inst/extdata/` as plain CSV/text files, so it can be edited without touching code. All console input and output goes through `R/ui.R`, which the tests replace. Run the tests with `devtools::test()`.

Saves from the earlier `0.0.0.9000` release can still be opened with `load_game()`.

## Feedback

This is a little fun project, but I would still value your feedback and
suggestions! Either raise an issue or submit a pull request.
