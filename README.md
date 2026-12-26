# VM0010

A Quarto book that works through all 48 equations of Verra's methodology VM0010 version 1.4, Improved Forest Management, Logged to Protected Forest. The code is in R.

Read the book at <https://seamusrobertmurphy.github.io/VM0010/>.

## Chapters

1. [Overview](https://seamusrobertmurphy.github.io/VM0010/index.html), rules, corrections and equation index
2. [Forest Inventory](https://seamusrobertmurphy.github.io/VM0010/02-inventory.html), equations 1 and 2
3. [Harvested Carbon](https://seamusrobertmurphy.github.io/VM0010/03-harvested-carbon.html), equations 3 to 7
4. [Wood Products](https://seamusrobertmurphy.github.io/VM0010/04-wood-products.html), equations 8 to 11
5. [Fuel Emissions](https://seamusrobertmurphy.github.io/VM0010/05-fuel-emissions.html), equations 12 to 21, 47 and 48
6. [Baseline Emissions](https://seamusrobertmurphy.github.io/VM0010/06-baseline.html), equations 22 to 28
7. [Project Emissions](https://seamusrobertmurphy.github.io/VM0010/07-project.html), equations 29 to 39
8. [Net Reductions](https://seamusrobertmurphy.github.io/VM0010/08-reductions.html), equations 40 to 42
9. [Carbon Credits](https://seamusrobertmurphy.github.io/VM0010/09-credits.html), equations 43 to 46

## Example data

The tree diameters and species are real, from the Smithsonian forest plot at Front Royal, Virginia, supplied as `scbi_stem1` in the R package [allodb](https://github.com/ropensci/allodb). The plots, strata, harvest schedule, fuel use, fire and storm are dummy values. No figure describes a real project.

## Build

Run `quarto render` in this folder. It needs the R packages `dplyr`, `tidyr`, `ggplot2`, `scales`, `kableExtra`, `BIOMASS` and `allodb`. The book is written to `docs/`, and the code of every chapter to `VM0010.R`.
