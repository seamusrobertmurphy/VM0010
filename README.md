# VM0010

A Quarto guide that works through all 48 equations of Verra's methodology VM0010 version 1.4, Improved Forest Management, Logged to Protected Forest. The code is in R.

Read the guide at <https://seamusrobertmurphy.github.io/VM0010/>.

## Chapters

1. [Forest Inventory](https://seamusrobertmurphy.github.io/VM0010/02-inventory.html). Merchantable timber volume from sample plots, equations 1 and 2.
2. [Harvested Carbon](https://seamusrobertmurphy.github.io/VM0010/03-harvested-carbon.html). Carbon in harvested trees, extracted logs and logging slash, equations 3 to 7.
3. [Wood Products](https://seamusrobertmurphy.github.io/VM0010/04-wood-products.html). Carbon stored in and released from wood products, equations 8 to 11.
4. [Fuel Emissions](https://seamusrobertmurphy.github.io/VM0010/05-fuel-emissions.html). Fuel and electricity used in logging, transport and milling, equations 12 to 21, 47 and 48.
5. [Baseline Emissions](https://seamusrobertmurphy.github.io/VM0010/06-baseline.html). Yearly emissions had the forest been logged, equations 22 to 28.
6. [Project Emissions](https://seamusrobertmurphy.github.io/VM0010/07-project.html). Growth of the protected forest, less fire, storms and illegal logging, equations 29 to 39.
7. [Net Reductions](https://seamusrobertmurphy.github.io/VM0010/08-reductions.html). Leakage, uncertainty, emission reductions and removals, equations 40 to 42.
8. [Carbon Credits](https://seamusrobertmurphy.github.io/VM0010/09-credits.html). Buffer contribution and Verified Carbon Units, equations 43 to 46.
9. [Equations](https://seamusrobertmurphy.github.io/VM0010/equations.html), appendix
10. [Data Audit](https://seamusrobertmurphy.github.io/VM0010/appendix.html), appendix

## Input Data

The tree diameters and species are real, from the Smithsonian forest plot at Front Royal, Virginia, supplied as `scbi_stem1` in the R package [allodb](https://github.com/ropensci/allodb). The plots, strata, harvest schedule, fuel use, fire and storm are dummy values. No figure describes a real project.

## Build

Run `quarto render` in this folder. It needs the R packages `dplyr`, `tidyr`, `ggplot2`, `scales`, `BIOMASS` and `allodb`. The site is written to `docs/`, and the code of every chapter to `VM0010.R`.
