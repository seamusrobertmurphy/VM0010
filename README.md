# Reporting Template
Seamus Murphy
2024-11-04

The rendered page is at <https://seamusrobertmurphy.github.io/VM0010/>.

# 1. Import

#### Import dummy data

``` r
set.seed(333)
dataset_raw <- openxlsx::read.xlsx("./assets/dataset_raw.xlsx")
write.csv(dataset_raw, "./assets/dataset_tidy.csv", row.names = FALSE)
dataset_tidy <- read.csv("./assets/dataset_tidy.csv")
dataset_tidy |> kbl() |> kable_styling()
```

| Stratum..i. | Plot..sp. | Species..j. | Tree..l. | Volume..V\_.l.j.I.sp.. |
|------------:|----------:|:------------|:---------|-----------------------:|
|           1 |         1 | Sp1         | t1       |                   3.30 |
|           1 |         1 | Sp1         | t2       |                   4.80 |
|           1 |         1 | Sp1         | t3       |                   4.08 |
|           1 |         2 | Sp4         | t1       |                   1.50 |
|           1 |         2 | Sp4         | t2       |                   1.68 |
|           2 |         1 | Sp1         | t1       |                   1.38 |
|           2 |         1 | Sp2         | t2       |                   3.24 |
|           2 |         1 | Sp3         | t3       |                   3.72 |
|           2 |         1 | sp4         | t4       |                   2.94 |
|           2 |         1 | Sp5         | t5       |                   3.36 |

#### Review dummy data

``` r
str(dataset_tidy)
dplyr::count(dataset_tidy, Species..j.)

saveHTML(dataMaid::makeDataReport(
  dataset_tidy,
  output = "html",
  codebook = TRUE,
  onlyProblematic = TRUE,
  visuals = setVisuals(all = "basicVisual"),
  replace = TRUE
  )
) # output "dataMaid_dataset_tidy.html" shown in Appendix A.1
```

    'data.frame':   10 obs. of  5 variables:
     $ Stratum..i.          : int  1 1 1 1 1 2 2 2 2 2
     $ Plot..sp.            : int  1 1 1 2 2 1 1 1 1 1
     $ Species..j.          : chr  "Sp1" "Sp1" "Sp1" "Sp4" ...
     $ Tree..l.             : chr  "t1" "t2" "t3" "t1" ...
     $ Volume..V_.l.j.I.sp..: num  3.3 4.8 4.08 1.5 1.68 1.38 3.24 3.72 2.94 3.36

| Species..j. |   n |
|:------------|----:|
| Sp1         |   4 |
| Sp2         |   1 |
| Sp3         |   1 |
| Sp4         |   2 |
| Sp5         |   1 |
| sp4         |   1 |

# 2. Tidy

#### Tidy dummy data

Clean dataset and relabel to match [VM0010 Verra
Methodology](https://verra.org/wp-content/uploads/2018/03/VM0010-Methodology-for-IMF-LtPF-v1.3_0.pdf)
and [Tidyverse style guide](https://style.tidyverse.org/)

``` r
data.table::setnames(dataset_tidy, old = "Stratum..i.", new = "stratum_i", skip_absent = TRUE)
data.table::setnames(dataset_tidy, old = "Species..j.", new = "species_j", skip_absent = TRUE)
data.table::setnames(dataset_tidy, old = "Plot..sp.", new = "plot_sp", skip_absent = TRUE)
data.table::setnames(dataset_tidy, old = "Tree..l.", new = "tree_l", skip_absent = TRUE)
data.table::setnames(dataset_tidy, old = "Volume..V_.l.j.I.sp..", new = "volume", skip_absent = TRUE)
dataset_tidy$species_j[dataset_tidy$species_j == "sp4"] <- "Sp4"
dataset_tidy$species_j  = as.factor(dataset_tidy$species_j)
dataset_tidy$stratum_i  = as.factor(dataset_tidy$stratum_i)
```

Compute new variables & save copy of cleaned `dataset_tidy.csv`

``` r
dataset_tidy$bcef_r     = 0.7
dataset_tidy$cf         = 0.5
dataset_tidy$d          = 0.5
dataset_tidy$a_sp       = 0.1
dataset_tidy$a_sp_m2    = dataset_tidy$a_sp * 10000

dataset_tidy = dataset_tidy %>%
  group_by(stratum_i) %>%
  mutate(a_I_m2 = sum(a_sp_m2), a_I_ha = sum(a_sp)) 

write.csv(dataset_tidy, "./assets/dataset_tidy.csv", row.names = FALSE)
dataset_tidy |> kbl() |> kable_styling()
```

| stratum_i | plot_sp | species_j | tree_l | volume | bcef_r |  cf |   d | a_sp | a_sp_m2 | a_I_m2 | a_I_ha |
|:----------|--------:|:----------|:-------|-------:|-------:|----:|----:|-----:|--------:|-------:|-------:|
| 1         |       1 | Sp1       | t1     |   3.30 |    0.7 | 0.5 | 0.5 |  0.1 |    1000 |   5000 |    0.5 |
| 1         |       1 | Sp1       | t2     |   4.80 |    0.7 | 0.5 | 0.5 |  0.1 |    1000 |   5000 |    0.5 |
| 1         |       1 | Sp1       | t3     |   4.08 |    0.7 | 0.5 | 0.5 |  0.1 |    1000 |   5000 |    0.5 |
| 1         |       2 | Sp4       | t1     |   1.50 |    0.7 | 0.5 | 0.5 |  0.1 |    1000 |   5000 |    0.5 |
| 1         |       2 | Sp4       | t2     |   1.68 |    0.7 | 0.5 | 0.5 |  0.1 |    1000 |   5000 |    0.5 |
| 2         |       1 | Sp1       | t1     |   1.38 |    0.7 | 0.5 | 0.5 |  0.1 |    1000 |   5000 |    0.5 |
| 2         |       1 | Sp2       | t2     |   3.24 |    0.7 | 0.5 | 0.5 |  0.1 |    1000 |   5000 |    0.5 |
| 2         |       1 | Sp3       | t3     |   3.72 |    0.7 | 0.5 | 0.5 |  0.1 |    1000 |   5000 |    0.5 |
| 2         |       1 | Sp4       | t4     |   2.94 |    0.7 | 0.5 | 0.5 |  0.1 |    1000 |   5000 |    0.5 |
| 2         |       1 | Sp5       | t5     |   3.36 |    0.7 | 0.5 | 0.5 |  0.1 |    1000 |   5000 |    0.5 |

# 3. Equations

Note all four equations that follow derive estimates according to
specific species, whether measured at the plot level, stratum or
globally. Hence, caution is advised when computing initial, absolute
estimates and when deriving or applying hectare expansion factors.

On page 19 of [VM0010
Methodology](https://verra.org/wp-content/uploads/2024/10/VM0010_IFM_LtPF_v1.4_Clean_10282024.pdf),
‘equation 1’ calculates merchantable timber volume in cubic meters using
the following:

#### EQ1: Plot biomass

$$V_{j,i|sp} = \sum_{l = 1}^{L} V_{l,j,i,sp}$$

where $V_{j,i|sp}$ refers to the sum of merchantable volume of species
*j* from plot *sp* in stratum *i,* as computed in the following.

``` r
dataset_tidy = dataset_tidy |>
  group_by(species_j, stratum_i, plot_sp) |>
  mutate(vji_sp_m3 = sum(volume))

# compute new variable 'vji_sp_m3'
data.table::setDT(dataset_tidy)[, .(
  vji_sp_m3 = sum(volume)
  ),
  by = .(stratum_i, plot_sp, species_j)
] |> kbl() |> kable_styling()
```

| stratum_i | plot_sp | species_j | vji_sp_m3 |
|:----------|--------:|:----------|----------:|
| 1         |       1 | Sp1       |     12.18 |
| 1         |       2 | Sp4       |      3.18 |
| 2         |       1 | Sp1       |      1.38 |
| 2         |       1 | Sp2       |      3.24 |
| 2         |       1 | Sp3       |      3.72 |
| 2         |       1 | Sp4       |      2.94 |
| 2         |       1 | Sp5       |      3.36 |

#### EQ2: Strata biomass

On page 19 of the VM0010 Methodology, ‘equation 2’ provides calculation
of merchantable timber volume of a species at the stratum level:

$$V_{j,i|BSL} = \displaystyle \frac{1}{SP} \sum_{sp=1}^{sp} \displaystyle \frac{V_{j,i,sp}}{A_{sp}}$$

where $V_{j,i|BSL}$ refers to the <u>***mean***</u> merchantable timber
volume of species *j* measured across all plots within stratum *i* in
the baseline scenario. Volume estimates are derived in terms of
m<sup>3</sup>/ha<sup>-1</sup> using an expansion factor derived as the
ratio of plot area 1,000m<sup>2</sup> to 10,000m<sup>2</sup>, as
follows.

``` r
dataset_tidy = dataset_tidy |>
  group_by(stratum_i) |>
  mutate(sp_n = n_distinct(plot_sp)) |>
  group_by(stratum_i, species_j) |>
  mutate(vji_ha_m3 = sum(volume / a_sp) / sp_n)

data.table::setDT(dataset_tidy)[, .(
  vji_sp_m3,
  vji_ha_m3
  ),
  by = .(stratum_i, species_j)
] |> kbl() |> kable_styling()
```

| stratum_i | species_j | vji_sp_m3 | vji_ha_m3 |
|:----------|:----------|----------:|----------:|
| 1         | Sp1       |     12.18 |      60.9 |
| 1         | Sp1       |     12.18 |      60.9 |
| 1         | Sp1       |     12.18 |      60.9 |
| 1         | Sp4       |      3.18 |      15.9 |
| 1         | Sp4       |      3.18 |      15.9 |
| 2         | Sp1       |      1.38 |      13.8 |
| 2         | Sp2       |      3.24 |      32.4 |
| 2         | Sp3       |      3.72 |      37.2 |
| 2         | Sp4       |      2.94 |      29.4 |
| 2         | Sp5       |      3.36 |      33.6 |

#### EQ3: Harvest carbon

On page 20 of the VM0010 Methodology, ‘equation 3’ provides calculation
of carbon stock of harvested timber volumes for species *i* in stratum
*i*.

In the absence of harvest plan data, carbon stocks of commercial timber
will be derived from the full inventory `dataset_tidy`.

This differs to ‘equation 3’ below, which measures mean carbon stock
from volumes of ‘harvested biomass’ $C_{HB,j,i|BSL}$ comprised of
volumes estimates from extracted timber that is destined off-site for
market sales, in addition to volume estimates from extracted timber that
is remaining on-site due to damage or use during site operations and
road construction. The difference in destinations of these carbon stocks
means that alternative carbon factors must be applied in their
calculation, as indicated in following two equations

$$C_{HB,j,i|BSL} = (V_{EX,j,i|BSL} + V_{EX,INF,j,i|BSL} ) * BCEF_{R} * CF_{j}$$

Carbon estimates are calculated in units of metric tons per hectare
(tC/ha<sup>-1</sup>) by multiplying mean volume per hectare of extracted
timber of species *i* from stratum *j* by the carbon fraction $CF$
(default = 0.5) and biomass conversion and expansion factor $BCEF_{R}$
of that species. If needed, VM0010 methoodology provides guidance on
approriate literature source for defining CF with prioritiy of local
forest types over national and regional forest types, over forest types
from neighboring countries. However, if defaulting to global forest type
values, recommendations point to chapter four of (Krey et al., n.d.)
that cite value of 1.11. We rely on the provided value of 0.7.

``` r
dataset_tidy <- dataset_tidy %>%
  mutate(v_ex_inf = 0, chb_ha_tC = (vji_ha_m3 + v_ex_inf) * bcef_r * cf)

data.table::setDT(dataset_tidy)[, .(
  vji_sp_m3,
  vji_ha_m3,
  chb_ha_tC
  ),
  by = .(stratum_i, species_j)
] |> kbl() |> kable_styling()
```

| stratum_i | species_j | vji_sp_m3 | vji_ha_m3 | chb_ha_tC |
|:----------|:----------|----------:|----------:|----------:|
| 1         | Sp1       |     12.18 |      60.9 |    21.315 |
| 1         | Sp1       |     12.18 |      60.9 |    21.315 |
| 1         | Sp1       |     12.18 |      60.9 |    21.315 |
| 1         | Sp4       |      3.18 |      15.9 |     5.565 |
| 1         | Sp4       |      3.18 |      15.9 |     5.565 |
| 2         | Sp1       |      1.38 |      13.8 |     4.830 |
| 2         | Sp2       |      3.24 |      32.4 |    11.340 |
| 2         | Sp3       |      3.72 |      37.2 |    13.020 |
| 2         | Sp4       |      2.94 |      29.4 |    10.290 |
| 2         | Sp5       |      3.36 |      33.6 |    11.760 |

#### EQ4: Extracted carbon

“Not all of the harvested biomass leaves the forest because the timber
harvested has two components: 1) wood removed to market (extracted
timber) and 2) wood remaining in the forest as a result of harvest”
(VM0010, 2024:21).

To account for all harvest removals, ‘equation 4’ computes mean carbon
of species *i* in stratum *j* by adding mean timber to market
($V_{EX,j,i|BSL}$) and mean timber used in harvest infrastructure
($V_{EX,INF,j,i|BSL}$). This sum is then multiplied by the wood density
$D$ and carbon fraction $CF$ of that species and reported in units of
tC.ha<sup>-1</sup> using the following formula:

$$C_{EX,j,i|BSL} = (V_{EX,j,i|BSL} + V_{EX,INF,j,i|BSL} ) * D_{j} * CF_{j}$$

``` r
dataset_tidy <- dataset_tidy %>%
  mutate(cex_ha_tC = (vji_ha_m3 + v_ex_inf) * d * cf)

data.table::setDT(dataset_tidy)[, .(
  vji_sp_m3,
  vji_ha_m3,
  chb_ha_tC,
  cex_ha_tC
  ),
  by = .(stratum_i, species_j)
] |> kbl() |> kable_styling()
```

| stratum_i | species_j | vji_sp_m3 | vji_ha_m3 | chb_ha_tC | cex_ha_tC |
|:----------|:----------|----------:|----------:|----------:|----------:|
| 1         | Sp1       |     12.18 |      60.9 |    21.315 |    15.225 |
| 1         | Sp1       |     12.18 |      60.9 |    21.315 |    15.225 |
| 1         | Sp1       |     12.18 |      60.9 |    21.315 |    15.225 |
| 1         | Sp4       |      3.18 |      15.9 |     5.565 |     3.975 |
| 1         | Sp4       |      3.18 |      15.9 |     5.565 |     3.975 |
| 2         | Sp1       |      1.38 |      13.8 |     4.830 |     3.450 |
| 2         | Sp2       |      3.24 |      32.4 |    11.340 |     8.100 |
| 2         | Sp3       |      3.72 |      37.2 |    13.020 |     9.300 |
| 2         | Sp4       |      2.94 |      29.4 |    10.290 |     7.350 |
| 2         | Sp5       |      3.36 |      33.6 |    11.760 |     8.400 |

#### EQ5: Slash carbon

$$\Delta C_{DWSLASH,i,p|BSL} = \sum_{j=1}^{J} [C_{HB,j,i|BSL} - C_{EX,j,i|BSL} + C_{RSD,j,i|BSL} + C_{notHB,inf,j,i|BSL}]$$

Equation 5 computes carbon change produced by slash as “the difference
between the total carbon stock of the harvested biomass and the carbon
stock of the extracted timber, plus the residual stand damage and
biomass of trees left to decay as a result forestry infrastructure
establishment”. Specifically, values of $C_{notHB,inf,j,i|BSL}$ are
computed by applying a fractional value of timber used in harvesting
infrastructure development ($F_{V,INF,HWP}$), which the project
proponent provides. If no credible estimate exists, all timber cleared
for infrastructure is assumed to be processed into sawnwood, a fraction
of 100% (VM0010, 2024:54). The result is computed below equation 7, once
equations 6 and 7 are in place.

#### EQ6: Damaged carbon

$C_{RSD,j,i|BSL}$ is defined in units of tC·ha<sup>-1</sup> as mean
carbon change from residual stand damage as computed in the following:

$$C_{RSD,j,i|BSL} = C_{EX,j,i|BSL} \times F_{RSD|BSL}$$

where $F_{RSD|BSL}$ represents a dimensionless value for the factor of
“residual stand damage” per species in that area. On page 56 of the
VM0010 document, residual stand damage values are listed by country. The
value of 1.74 for the Republic of Congo (Brown et al. 2005) was applied
in the following:

``` r
dataset_tidy = dataset_tidy %>%
  mutate(f_rsd = 1.74)

dataset_tidy = dataset_tidy %>%
  mutate(c_rsd = cex_ha_tC * f_rsd)

data.table::setDT(dataset_tidy)[, .(
  vji_sp_m3,
  vji_ha_m3,
  chb_ha_tC,
  c_rsd
  ),
  by = .(stratum_i, species_j)
] |> kbl() |> kable_styling()
```

| stratum_i | species_j | vji_sp_m3 | vji_ha_m3 | chb_ha_tC |   c_rsd |
|:----------|:----------|----------:|----------:|----------:|--------:|
| 1         | Sp1       |     12.18 |      60.9 |    21.315 | 26.4915 |
| 1         | Sp1       |     12.18 |      60.9 |    21.315 | 26.4915 |
| 1         | Sp1       |     12.18 |      60.9 |    21.315 | 26.4915 |
| 1         | Sp4       |      3.18 |      15.9 |     5.565 |  6.9165 |
| 1         | Sp4       |      3.18 |      15.9 |     5.565 |  6.9165 |
| 2         | Sp1       |      1.38 |      13.8 |     4.830 |  6.0030 |
| 2         | Sp2       |      3.24 |      32.4 |    11.340 | 14.0940 |
| 2         | Sp3       |      3.72 |      37.2 |    13.020 | 16.1820 |
| 2         | Sp4       |      2.94 |      29.4 |    10.290 | 12.7890 |
| 2         | Sp5       |      3.36 |      33.6 |    11.760 | 14.6160 |

#### EQ7: Undamaged carbon

Equation 7 computes the mean carbon stock of trees that were cleared for
forestry infrastructure but **not** extracted, as follows.

$$C_{notHB,inf,j,i|BSL} = V_{notEX,inf,j,i|BSL} \times BCEF_R \times CF_j$$

The dummy inventory holds no infrastructure plan, so the cleared volume
was set to zero. A project with a harvest plan replaces `v_inf` with its
own cleared volume in m<sup>3</sup> ha<sup>-1</sup>.

``` r
strata <- dataset_tidy |>
  as_tibble() |>
  distinct(stratum_i, species_j, vji_ha_m3, v_ex_inf, bcef_r, cf, chb_ha_tC, cex_ha_tC, c_rsd) |>
  mutate(v_inf = 0, f_v_inf_hwp = 1, v_notex_inf = v_inf * (1 - f_v_inf_hwp), c_nothb_inf = v_notex_inf * bcef_r * cf)

strata |> select(stratum_i, species_j, vji_ha_m3, v_ex_inf, v_notex_inf, c_nothb_inf) |> kbl(digits = 2) |> kable_styling()
```

| stratum_i | species_j | vji_ha_m3 | v_ex_inf | v_notex_inf | c_nothb_inf |
|:----------|:----------|----------:|---------:|------------:|------------:|
| 1         | Sp1       |      60.9 |        0 |           0 |           0 |
| 1         | Sp4       |      15.9 |        0 |           0 |           0 |
| 2         | Sp1       |      13.8 |        0 |           0 |           0 |
| 2         | Sp2       |      32.4 |        0 |           0 |           0 |
| 2         | Sp3       |      37.2 |        0 |           0 |           0 |
| 2         | Sp4       |      29.4 |        0 |           0 |           0 |
| 2         | Sp5       |      33.6 |        0 |           0 |           0 |

With equations 6 and 7 in place, equation 5 was computed for each
stratum.

``` r
slash <- strata |>
  summarise(c_dwslash = sum(chb_ha_tC - cex_ha_tC + c_rsd + c_nothb_inf), .by = stratum_i)

slash |> kbl(digits = 2) |> kable_styling()
```

| stratum_i | c_dwslash |
|:----------|----------:|
| 1         |     41.09 |
| 2         |     78.32 |

#### EQ8: Wood products

Equation 8 sums the carbon stock of extracted timber across species in
each stratum.

$$C_{EX,i|BSL} = \sum_{j=1}^{J} C_{EX,j,i|BSL}$$

The extracted timber is then assigned to wood product classes $k$, using
local expert knowledge of harvest activities and markets. The shares
below are dummy values.

``` r
# Wood waste (WW), short-lived (SLF) and oxidised (OF, tropical) fractions, VM0010 v1.4, section 9.1, page 69
# https://verra.org/wp-content/uploads/2024/10/VM0010_IFM_LtPF_v1.4_Clean_10282024.pdf
products <- tibble(
  product_k = c("Sawnwood", "Wood-based panels", "Other industrial roundwood", "Paper and paperboard"),
  share = c(0.60, 0.20, 0.15, 0.05),
  ww = 0.24,
  slf = c(0.12, 0.06, 0.18, 0.24),
  of = c(0.86, 0.98, 0.99, 0.99))

hwp <- strata |>
  summarise(c_ex = sum(cex_ha_tC), .by = stratum_i) |>
  tidyr::expand_grid(products) |>
  mutate(c_ex_k = c_ex * share)

hwp |> select(stratum_i, product_k, share, c_ex, c_ex_k) |> kbl(digits = 2) |> kable_styling()
```

| stratum_i | product_k                  | share | c_ex | c_ex_k |
|:----------|:---------------------------|------:|-----:|-------:|
| 1         | Sawnwood                   |  0.60 | 19.2 |  11.52 |
| 1         | Wood-based panels          |  0.20 | 19.2 |   3.84 |
| 1         | Other industrial roundwood |  0.15 | 19.2 |   2.88 |
| 1         | Paper and paperboard       |  0.05 | 19.2 |   0.96 |
| 2         | Sawnwood                   |  0.60 | 36.6 |  21.96 |
| 2         | Wood-based panels          |  0.20 | 36.6 |   7.32 |
| 2         | Other industrial roundwood |  0.15 | 36.6 |   5.49 |
| 2         | Paper and paperboard       |  0.05 | 36.6 |   1.83 |

#### EQ9: HWP carbon loss <sup>year-0</sup>

Equation 9 calculates the carbon emitted at the time of harvest, as
follows.

$$\Delta C_{WP0,i|BSL} = \sum_{k} C_{EX,i,k|BSL} \times (WW_k + SLF_k)$$

where $WW_k$ is the fraction lost as wood waste and $SLF_k$ is the
fraction held in products that last less than three years. The wood
waste fraction of 0.24 applies to developing countries (Winjum, Brown,
and Schlamadinger 1998).

``` r
hwp <- hwp |> mutate(c_wp0 = c_ex_k * (ww + slf))

hwp |> select(stratum_i, product_k, c_ex_k, ww, slf, c_wp0) |> kbl(digits = 2) |> kable_styling()
```

| stratum_i | product_k                  | c_ex_k |   ww |  slf | c_wp0 |
|:----------|:---------------------------|-------:|-----:|-----:|------:|
| 1         | Sawnwood                   |  11.52 | 0.24 | 0.12 |  4.15 |
| 1         | Wood-based panels          |   3.84 | 0.24 | 0.06 |  1.15 |
| 1         | Other industrial roundwood |   2.88 | 0.24 | 0.18 |  1.21 |
| 1         | Paper and paperboard       |   0.96 | 0.24 | 0.24 |  0.46 |
| 2         | Sawnwood                   |  21.96 | 0.24 | 0.12 |  7.91 |
| 2         | Wood-based panels          |   7.32 | 0.24 | 0.06 |  2.20 |
| 2         | Other industrial roundwood |   5.49 | 0.24 | 0.18 |  2.31 |
| 2         | Paper and paperboard       |   1.83 | 0.24 | 0.24 |  0.88 |

#### EQ10: HWP carbon store

Equation 10 computes the carbon that enters the wood products pool and
is not emitted at harvest.

$$C_{WP,i|BSL} = \sum_{k} (C_{EX,i,k|BSL} - \Delta C_{WP0,i|BSL})$$

The loss from equation 9 was subtracted within each product class.
Subtracting the stratum total from every class would count the same loss
once per class.

``` r
hwp <- hwp |> mutate(c_wp = c_ex_k - c_wp0)

hwp |> select(stratum_i, product_k, c_ex_k, c_wp0, c_wp) |> kbl(digits = 2) |> kable_styling()
```

| stratum_i | product_k                  | c_ex_k | c_wp0 |  c_wp |
|:----------|:---------------------------|-------:|------:|------:|
| 1         | Sawnwood                   |  11.52 |  4.15 |  7.37 |
| 1         | Wood-based panels          |   3.84 |  1.15 |  2.69 |
| 1         | Other industrial roundwood |   2.88 |  1.21 |  1.67 |
| 1         | Paper and paperboard       |   0.96 |  0.46 |  0.50 |
| 2         | Sawnwood                   |  21.96 |  7.91 | 14.05 |
| 2         | Wood-based panels          |   7.32 |  2.20 |  5.12 |
| 2         | Other industrial roundwood |   5.49 |  2.31 |  3.18 |
| 2         | Paper and paperboard       |   1.83 |  0.88 |  0.95 |

#### EQ11: HWP carbon loss <sup>year-100</sup>

Equation 11 computes the carbon in wood products that are retired
between 3 and 100 years after harvest.

$$\Delta C_{WP100,i,p|BSL} = \sum_{k} (C_{WP,i|BSL} \times OF_k)$$

where $OF_k$ is the fraction of carbon in product type *k* that is
emitted over that period, given by forest region.

<img src="./assets/OF-VM0010.png" data-fig-align="center" width="500" />

The tropical fractions were applied within each product class, then
summed by stratum.

``` r
hwp <- hwp |> mutate(c_wp100 = c_wp * of)

pools <- hwp |>
  summarise(c_ex = sum(c_ex_k), c_wp0 = sum(c_wp0), c_wp = sum(c_wp), c_wp100 = sum(c_wp100), .by = stratum_i) |>
  left_join(slash, by = "stratum_i")

pools |> kbl(digits = 2) |> kable_styling()
```

| stratum_i | c_ex | c_wp0 |  c_wp | c_wp100 | c_dwslash |
|:----------|-----:|------:|------:|--------:|----------:|
| 1         | 19.2 |  6.97 | 12.23 |   11.12 |     41.09 |
| 2         | 36.6 | 13.29 | 23.31 |   21.20 |     78.32 |

#### Harvest schedule

Equations 13 to 28 need the area logged in each stratum and land parcel,
and the year of harvest. The dummy schedule logs one parcel a year for
30 years. Each parcel holds 60 ha of stratum 1 and 40 ha of stratum 2.

``` r
schedule <- tidyr::expand_grid(parcel_p = 1:30, stratum_i = factor(1:2)) |>
  mutate(area_ha = if_else(stratum_i == "1", 60, 40), harvest_year = parcel_p)

logged <- schedule |>
  left_join(summarise(strata, v_ex = sum(vji_ha_m3), .by = stratum_i), by = "stratum_i") |>
  summarise(volume_m3 = sum(v_ex * area_ha), area_ha = sum(area_ha), .by = harvest_year)

logged |> head(5) |> kbl(digits = 0) |> kable_styling()
```

| harvest_year | volume_m3 | area_ha |
|-------------:|----------:|--------:|
|            1 |     10464 |     100 |
|            2 |     10464 |     100 |
|            3 |     10464 |     100 |
|            4 |     10464 |     100 |
|            5 |     10464 |     100 |

#### EQ12: Fuel emissions

Total fuel emissions are the sum of the sources in Table 2, page 12 of
[VM0010](https://verra.org/wp-content/uploads/2024/10/VM0010_IFM_LtPF_v1.4_Clean_10282024.pdf).
Version 1.4 divided this sum by 44/12. Verra removed that division on 4
September 2026 because the inputs were already in tCO<sub>2</sub>e
(Verra 2026). The corrected equation is as follows.

$$C_{FUEL} = E_{HARVEST} + E_{HAULING} + E_{TRANSPORT} + E_{PROCESSING}$$

Accounting for fuel is optional, and leaving it out is conservative. The
four sources follow in equations 13 to 21, and the total is computed
after equation 21.

#### EQ47-48: Fuel factor

Equation 48 converts an emission factor per unit of energy into a factor
per kilolitre of fuel. Equation 47 converts methane and nitrous oxide to
CO<sub>2</sub> equivalents.

$$EF_{FUEL-GHG} = \frac{EF_{IPCC-FUEL} \times HV_{FUEL} \times \rho_{FUEL}}{1000}$$

$$EF = EF_{CH4} \times GWP_{CH4} + EF_{N2O} \times GWP_{N2O}$$

The emission factors are the IPCC defaults for diesel in forestry
machinery and in road transport (IPCC 2006b, Tables 3.3.1, 3.2.1 and
3.2.2). The heating value is the IPCC default for diesel, 43.0 TJ per
thousand tonnes (IPCC 2006a, Table 1.2). The density is a placeholder,
which a project replaces with the value for its own fuel.

``` r
# Global warming potentials, VCS Standard v4.4, Table 2 (IPCC Fifth Assessment Report)
# https://verra.org/wp-content/uploads/2022/12/VCS-Standard-v4.4-FINAL.pdf
gwp <- c(co2 = 1, ch4 = 28, n2o = 265)
# Diesel emission factors in kg per TJ, 2006 IPCC Guidelines, volume 2, chapter 3
# Forestry machinery, Table 3.3.1, page 3.36; road transport, Tables 3.2.1 and 3.2.2, pages 3.16 and 3.21
# https://www.ipcc-nggip.iges.or.jp/public/2006gl/pdf/2_Volume2/V2_3_Ch3_Mobile_Combustion.pdf
ef_forestry <- c(co2 = 74100, ch4 = 4.15, n2o = 28.6)
ef_transport <- c(co2 = 74100, ch4 = 3.9, n2o = 3.9)
# Diesel net calorific value, 43.0 TJ per Gg, 2006 IPCC Guidelines, volume 2, chapter 1, Table 1.2, page 1.18
# https://www.ipcc-nggip.iges.or.jp/public/2006gl/pdf/2_Volume2/V2_1_Ch1_Introduction.pdf
hv_tj_kg <- 43.0 / 1e6
density_kg_kl <- 840

ef_fuel <- sum(ef_forestry * hv_tj_kg * density_kg_kl / 1000 * gwp)
ef_road <- sum(ef_transport * hv_tj_kg * density_kg_kl / 1000 * gwp)
c(ef_fuel = ef_fuel, ef_road = ef_road)
```

     ef_fuel  ef_road 
    2.954443 2.717766 

#### EQ13: Harvesting fuel emissions

$$E_{HARVEST} = FC_{HARVEST} \times EF_{FUEL} \times \sum_{j,i,p} V_{EX,j,i|BSL} \times A_i$$

where $FC_{HARVEST}$ is the fuel used to fell and extract each cubic
metre of log (kL m<sup>-3</sup>) and $EF_{FUEL}$ is the fuel emission
factor (tCO<sub>2</sub>e kL<sup>-1</sup>). Both come from the project’s
own records, or from other companies in the region or published studies
where no records exist. The lower end of the harvester range was
applied, which is the conservative choice (Klvac and Skoupy 2009).

``` r
# Harvester fuel use, 1.28 to 1.73 L per m3, VM0010 v1.4, Table A4, page 90
# https://verra.org/wp-content/uploads/2024/10/VM0010_IFM_LtPF_v1.4_Clean_10282024.pdf
fuel <- logged |> mutate(e_harvest = 1.28 / 1000 * ef_fuel * volume_m3)

fuel |> head(3) |> kbl(digits = 1) |> kable_styling()
```

| harvest_year | volume_m3 | area_ha | e_harvest |
|-------------:|----------:|--------:|----------:|
|            1 |     10464 |     100 |      39.6 |
|            2 |     10464 |     100 |      39.6 |
|            3 |     10464 |     100 |      39.6 |

#### EQ14: Hauling fuel emissions

$$E_{HAULING} = FC_{HAULING} \times EF_{FUEL} \times \sum_{j,i} V_{EX,j,i|BSL} \times A_i$$

where $FC_{HAULING}$ is the fuel used to haul each cubic metre of log to
the collection depot. The dummy value was 1 litre per cubic metre.

``` r
fuel <- fuel |> mutate(e_hauling = 1 / 1000 * ef_fuel * volume_m3)

fuel |> head(3) |> kbl(digits = 1) |> kable_styling()
```

| harvest_year | volume_m3 | area_ha | e_harvest | e_hauling |
|-------------:|----------:|--------:|----------:|----------:|
|            1 |     10464 |     100 |      39.6 |      30.9 |
|            2 |     10464 |     100 |      39.6 |      30.9 |
|            3 |     10464 |     100 |      39.6 |      30.9 |

#### EQ15: Truck trips

$$N_{TRUCKS-TRANSPORT} = \frac{\sum_{j,i} V_{EX,j,i|BSL} \times A_i}{CAP_{TRUCK}}$$

where $CAP_{TRUCK}$ is the load of one truck, set here to a dummy value
of 30 m<sup>3</sup>.

``` r
fuel <- fuel |> mutate(n_trucks = volume_m3 / 30)
```

#### EQ16: Transport distance

$$KM_{TRANSPORT-TOTAL} = KM_{TRANSPORT} \times N_{TRUCKS-TRANSPORT} \times 2$$

where $KM_{TRANSPORT}$ is the shortest route from the depot to the mill,
set here to 50 km. The factor of 2 covers the return trip.

``` r
fuel <- fuel |> mutate(km_total = 50 * n_trucks * 2)
```

#### EQ17: Transport emissions

$$E_{TRANSPORT} = \frac{KM_{TRANSPORT-TOTAL}}{EFF_{VEHICLE}} \times EF_{FUEL}$$

where $EFF_{VEHICLE}$ is the distance driven per kilolitre of fuel, set
here to 2,000 km. Equation 17 takes the road transport factor,
`ef_road`.

``` r
fuel <- fuel |> mutate(e_transport = km_total / 2000 * ef_road)

fuel |> select(harvest_year, volume_m3, n_trucks, km_total, e_transport) |> head(3) |> kbl(digits = 1) |> kable_styling()
```

| harvest_year | volume_m3 | n_trucks | km_total | e_transport |
|-------------:|----------:|---------:|---------:|------------:|
|            1 |     10464 |    348.8 |    34880 |        47.4 |
|            2 |     10464 |    348.8 |    34880 |        47.4 |
|            3 |     10464 |    348.8 |    34880 |        47.4 |

#### EQ18: Mill electricity

$$Q_{PROCESSING} = \sum_{j,i} V_{EX,j,i|BSL} \times A_i \times E_{DEMAND}$$

where $E_{DEMAND}$ is the electricity used to process each cubic metre.
The value for Brazil, 20 kWh m<sup>-3</sup>, was applied.

``` r
# Sawmill electricity demand, Brazil, VM0010 v1.4, Table A5, page 91
# https://verra.org/wp-content/uploads/2024/10/VM0010_IFM_LtPF_v1.4_Clean_10282024.pdf
fuel <- fuel |> mutate(q_processing = volume_m3 * 20)
```

#### EQ19: Grid emissions

$$E_{PROCESSING} = Q_{PROCESSING} \times EF_{ELECTRICITY}$$

where $EF_{ELECTRICITY}$ is the national grid factor from the
International Energy Agency, set here to a dummy value of 0.0005
tCO<sub>2</sub>e kWh<sup>-1</sup>.

``` r
fuel <- fuel |> mutate(e_processing = q_processing * 0.0005)

fuel |> select(harvest_year, q_processing, e_processing) |> head(3) |> kbl(digits = 1) |> kable_styling()
```

| harvest_year | q_processing | e_processing |
|-------------:|-------------:|-------------:|
|            1 |       209280 |        104.6 |
|            2 |       209280 |        104.6 |
|            3 |       209280 |        104.6 |

#### EQ20: Generator size

Equations 20 and 21 replace equation 19 where the mill has no grid
supply.

$$PR_{GENERATOR} = \frac{Q_{PROCESSING}}{T_{GENERATOR}}$$

where $T_{GENERATOR}$ is the running time of the generator, set here to
2,000 hours a year.

``` r
generator <- fuel |> transmute(harvest_year, q_processing, pr_kw = q_processing / 2000)
```

#### EQ21: Generator emissions

$$E_{PROCESSING} = FC_{GENERATOR} \times T_{GENERATOR} \times EF_{FUEL}$$

where $FC_{GENERATOR}$ is the fuel used per hour, read from Table A3 for
the smallest generator that meets the power rating.

``` r
# Diesel generator fuel use at full load, kL per hour, VM0010 v1.4, Table A3, page 89
# https://verra.org/wp-content/uploads/2024/10/VM0010_IFM_LtPF_v1.4_Clean_10282024.pdf
table_a3 <- tibble(size_kw = c(20, 40, 60, 100, 125, 150, 200, 300, 500), fc_full = c(0.006, 0.015, 0.018, 0.028, 0.034, 0.041, 0.055, 0.081, 0.135))

generator <- generator |>
  left_join(table_a3, by = join_by(closest(pr_kw <= size_kw))) |>
  mutate(e_generator = fc_full * 2000 * ef_fuel)

generator |> head(3) |> kbl(digits = 3) |> kable_styling()
```

| harvest_year | q_processing |  pr_kw | size_kw | fc_full | e_generator |
|-------------:|-------------:|-------:|--------:|--------:|------------:|
|            1 |       209280 | 104.64 |     125 |   0.034 |     200.902 |
|            2 |       209280 | 104.64 |     125 |   0.034 |     200.902 |
|            3 |       209280 | 104.64 |     125 |   0.034 |     200.902 |

The example mill was on the grid, so equation 19 supplied the processing
term of equation 12.

``` r
fuel <- fuel |> mutate(c_fuel = e_harvest + e_hauling + e_transport + e_processing)

fuel |> select(harvest_year, e_harvest, e_hauling, e_transport, e_processing, c_fuel) |> head(3) |> kbl(digits = 1) |> kable_styling()
```

| harvest_year | e_harvest | e_hauling | e_transport | e_processing | c_fuel |
|-------------:|----------:|----------:|------------:|-------------:|-------:|
|            1 |      39.6 |      30.9 |        47.4 |        104.6 |  222.5 |
|            2 |      39.6 |      30.9 |        47.4 |        104.6 |  222.5 |
|            3 |      39.6 |      30.9 |        47.4 |        104.6 |  222.5 |

#### EQ22: Forest regrowth

$$C_{RG,i,p|BSL} = RGR_i \times t^*$$

where $RGR_i$ is the regrowth rate after harvest (tC ha<sup>-1</sup>
yr<sup>-1</sup>) and $t^*$ is the number of years since the project
started. The example used the IPCC growth rate for primary tropical
rainforest in Africa, 1.3 tonnes of dry matter per hectare a year (IPCC
2019).

``` r
# Aboveground net biomass growth in natural forests, 2019 Refinement, volume 4, chapter 4, Table 4.9
# https://www.ipcc-nggip.iges.or.jp/public/2019rf/index.html
rgr <- 1.3 * 0.5
years <- tibble(t = 1:30, c_rg = rgr * t)

years |> head(5) |> kbl(digits = 2) |> kable_styling()
```

|   t | c_rg |
|----:|-----:|
|   1 | 0.65 |
|   2 | 1.30 |
|   3 | 1.95 |
|   4 | 2.60 |
|   5 | 3.25 |

# 4. Baseline emissions

Verra corrected section 8.1 of the methodology in September 2025.
Baseline emissions are no longer averaged over the crediting period, and
each year carries its own losses (Verra 2025). Each parcel was therefore
placed in an age class for every project year.

``` r
ages <- schedule |>
  tidyr::expand_grid(t = 1:30) |>
  filter(harvest_year <= t) |>
  mutate(age = t - harvest_year + 1) |>
  left_join(pools, by = "stratum_i")
```

#### EQ23: Year one

$$\Delta C_{NET|BSL(1)} = \sum_{i,p} A_{1,i,p} \times \left(\frac{\Delta C_{DWSLASH,i,p|BSL}}{10} + \Delta C_{WP0,i,p|BSL} + \frac{\Delta C_{WP100,i,p|BSL}}{20}\right)$$

In the first year, a parcel loses a tenth of its slash, all of its
short-lived wood carbon and a twentieth of its longer-lived wood
products.

``` r
net_1 <- ages |> filter(age == 1) |> summarise(net_1 = sum(area_ha * (c_dwslash / 10 + c_wp0 + c_wp100 / 20)), .by = t)
```

#### EQ24: Years 2-10

$$\Delta C_{NET|BSL(2-10)} = \sum_{i,p} A_{2-10,i,p} \times \left(\frac{\Delta C_{DWSLASH,i,p|BSL}}{10} + \frac{\Delta C_{WP100,i,p|BSL}}{20}\right)$$

``` r
net_2_10 <- ages |> filter(between(age, 2, 10)) |> summarise(net_2_10 = sum(area_ha * (c_dwslash / 10 + c_wp100 / 20)), .by = t)
```

#### EQ25: Years 11-20

$$\Delta C_{NET|BSL(11-20)} = \sum_{i,p} A_{11-20,i,p} \times \frac{\Delta C_{WP100,i,p|BSL}}{20}$$

The slash has fully decayed by year 10, so only wood products remain.

``` r
net_11_20 <- ages |> filter(between(age, 11, 20)) |> summarise(net_11_20 = sum(area_ha * c_wp100 / 20), .by = t)
```

#### EQ26: Regrowth gain

$$\Delta C_{NET|BSL(1+)} = \sum_{i,p} A_{t^*,i,p} \times \Delta C_{RG,i|BSL}$$

where $A_{t^*,i,p}$ is the total area harvested up to year $t^*$.
Version 1.4 multiplies that whole area by $t^*$ years of regrowth,
including parcels logged that year. The table sets this beside a single
year of regrowth, `one_year`, which was the form used in version 1.3.
The printed version 1.4 form was carried forward, because it gives the
smaller baseline loss.

``` r
regrowth <- ages |>
  summarise(area_cum = sum(area_ha), .by = t) |>
  left_join(years, by = "t") |>
  mutate(net_rg = area_cum * c_rg, one_year = area_cum * rgr)

regrowth |> filter(t %in% c(1, 5, 10, 20, 30)) |> kbl(digits = 2) |> kable_styling()
```

|   t | area_cum |  c_rg | net_rg | one_year |
|----:|---------:|------:|-------:|---------:|
|   1 |      100 |  0.65 |     65 |       65 |
|   5 |      500 |  3.25 |   1625 |      325 |
|  10 |     1000 |  6.50 |   6500 |      650 |
|  20 |     2000 | 13.00 |  26000 |     1300 |
|  30 |     3000 | 19.50 |  58500 |     1950 |

#### EQ27: Baseline change

$$\Delta C_{NET|BSL,t^*} = \sum_{p=1}^{P} \left[-\Delta C_{NET,p|BSL(1)} - \Delta C_{NET,p|BSL(2-10)} - \Delta C_{NET,p|BSL(11-20)} + \Delta C_{NET,p|BSL(1+)}\right]$$

A negative result is a net loss of carbon from the forest.

``` r
baseline <- net_1 |>
  left_join(net_2_10, by = "t") |>
  left_join(net_11_20, by = "t") |>
  left_join(select(regrowth, t, net_rg), by = "t") |>
  mutate(across(everything(), \(x) coalesce(x, 0)), c_net_bsl = -net_1 - net_2_10 - net_11_20 + net_rg)
```

#### EQ28: Baseline CO<sub>2</sub>e

$$GHG_{NET|BSL,t^*} = \Delta C_{NET|BSL,t^*} \times \frac{44}{12}$$

``` r
baseline <- baseline |> mutate(ghg_bsl = c_net_bsl * 44 / 12)

baseline |> filter(t %in% c(1:10, 20, 30)) |> kbl(digits = 0) |> kable_styling()
```

|   t | net_1 | net_2_10 | net_11_20 | net_rg | c_net_bsl | ghg_bsl |
|----:|------:|---------:|----------:|-------:|----------:|--------:|
|   1 |  1585 |        0 |         0 |     65 |     -1520 |   -5574 |
|   2 |  1585 |      636 |         0 |    260 |     -1961 |   -7190 |
|   3 |  1585 |     1271 |         0 |    585 |     -2271 |   -8328 |
|   4 |  1585 |     1907 |         0 |   1040 |     -2452 |   -8991 |
|   5 |  1585 |     2542 |         0 |   1625 |     -2503 |   -9176 |
|   6 |  1585 |     3178 |         0 |   2340 |     -2423 |   -8885 |
|   7 |  1585 |     3814 |         0 |   3185 |     -2214 |   -8117 |
|   8 |  1585 |     4449 |         0 |   4160 |     -1874 |   -6873 |
|   9 |  1585 |     5085 |         0 |   5265 |     -1405 |   -5152 |
|  10 |  1585 |     5720 |         0 |   6500 |      -806 |   -2954 |
|  20 |  1585 |     5720 |       758 |  26000 |     17937 |   65768 |
|  30 |  1585 |     5720 |       758 |  58500 |     50437 |  184934 |

# 5. Project emissions

Project emissions combine forest growth with losses from fire, other
natural disturbance and illegal logging. Growth is counted only for
trees that would have been harvested in the baseline scenario.

#### EQ29: Plot carbon

$$C_{AB,j,i,t,sp|PRJ} = \sum_{l=1}^{L_{j,i,sp,t}} f_j(X,Y...) \times CF_j$$

where $f_j(X,Y...)$ is an equation that converts tree measurements to
aboveground biomass. The example used the pantropical equation of Chave
et al. (2014), which takes diameter, height and wood density. The dummy
inventory holds only volumes, so diameters were derived from them for a
tree 25 m tall with a form factor of 0.5. Each tree then grew 0.5 cm a
year for five years.

``` r
monitoring <- dataset_tidy |>
  as_tibble() |>
  mutate(h = 25, dbh_t1 = 100 * sqrt(volume / (0.5 * h * pi / 4)), dbh_t2 = dbh_t1 + 0.5 * 5) |>
  tidyr::pivot_longer(c(dbh_t1, dbh_t2), names_to = "event", names_prefix = "dbh_", values_to = "dbh") |>
  mutate(agb_t = BIOMASS::computeAGB(D = dbh, WD = d, H = h))

plot_species <- monitoring |>
  summarise(c_ab = sum(agb_t * cf), .by = c(event, stratum_i, plot_sp, a_sp, species_j))

plot_species |> tidyr::pivot_wider(names_from = event, values_from = c_ab) |> kbl(digits = 2) |> kable_styling()
```

| stratum_i | plot_sp | a_sp | species_j |   t1 |   t2 |
|:----------|--------:|-----:|:----------|-----:|-----:|
| 1         |       1 |  0.1 | Sp1       | 4.02 | 4.33 |
| 1         |       2 |  0.1 | Sp4       | 1.07 | 1.21 |
| 2         |       1 |  0.1 | Sp1       | 0.47 | 0.53 |
| 2         |       1 |  0.1 | Sp2       | 1.08 | 1.17 |
| 2         |       1 |  0.1 | Sp3       | 1.23 | 1.33 |
| 2         |       1 |  0.1 | Sp4       | 0.98 | 1.07 |
| 2         |       1 |  0.1 | Sp5       | 1.11 | 1.21 |

#### EQ30: Plot total

$$C_{AB,i,t,sp|PRJ} = \sum_{j=1}^{J} C_{AB,j,i,t,sp|PRJ}$$

``` r
plot_total <- plot_species |> summarise(c_ab = sum(c_ab), .by = c(event, stratum_i, plot_sp, a_sp))
```

#### EQ31: Stratum mean

$$C_{AB,i,t|PRJ} = \frac{1}{SP} \times \sum_{sp=1}^{SP} \frac{C_{AB,i,t,sp|PRJ}}{A_{sp}}$$

``` r
stratum_mean <- plot_total |>
  summarise(c_ab_ha = mean(c_ab / a_sp), .by = c(event, stratum_i)) |>
  tidyr::pivot_wider(names_from = event, values_from = c_ab_ha)

stratum_mean |> kbl(digits = 2) |> kable_styling()
```

| stratum_i |    t1 |    t2 |
|:----------|------:|------:|
| 1         | 25.47 | 27.69 |
| 2         | 48.67 | 53.07 |

#### EQ32: Annual growth

$$\Delta C_{AB,t|PRJ} = \sum_{i,p} \left(A_{t^*,i,p} \times \frac{C_{AB,i,t2|PRJ} - C_{AB,i,t1|PRJ}}{T}\right) \times \frac{44}{12}$$

where $T$ is the number of years between measurements. The growth rate
was multiplied by the area that the baseline would have harvested by
each year.

``` r
growth <- ages |>
  left_join(mutate(stratum_mean, growth_ha = (t2 - t1) / 5), by = "stratum_i") |>
  summarise(c_ab_prj = sum(area_ha * growth_ha) * 44 / 12, .by = t)

growth |> head(5) |> kbl(digits = 1) |> kable_styling()
```

|   t | c_ab_prj |
|----:|---------:|
|   1 |    226.6 |
|   2 |    453.2 |
|   3 |    679.8 |
|   4 |    906.4 |
|   5 |   1133.0 |

#### EQ33: Fire emissions

$$\Delta C_{DIST-FR,t|PRJ} = \sum_{i=1}^{M} A_{burn,i,t} \times B_{i,t|PRJ} \times COMF_i \times G_{g,i} \times 10^{-3} \times GWP_{CH4}$$

where $COMF_i$ is the share of biomass burnt and $G_{g,i}$ is the
methane released per kilogram burnt. The methodology prints a warming
potential of 21 for methane. The VCS Standard has since required the
value of 28 applied here. The dummy fire burnt 10 ha of stratum 1 in
year 3.

#### EQ34: Biomass exposed

$$B_{i,t|PRJ} = \sum_{j} V_{EX,j,i|BSL} \times BCEF_R$$

This is the biomass that stands in the project scenario but would have
been harvested in the baseline. It feeds equation 33.

``` r
# Combustion factor, all primary tropical forests, and methane factor, tropical forest
# 2019 Refinement, volume 4, chapter 2, Tables 2.6 and 2.5
# https://www.ipcc-nggip.iges.or.jp/public/2019rf/index.html
biomass <- strata |> summarise(b_prj = sum(vji_ha_m3 * bcef_r), c_ab_bsl = sum(chb_ha_tC), .by = stratum_i)

fire <- tibble(t = 3, stratum_i = factor(1, levels = 1:2), a_burn = 10) |>
  left_join(biomass, by = "stratum_i") |>
  mutate(c_fire = a_burn * b_prj * 0.36 * 6.8 * 1e-3 * gwp[["ch4"]])

fire |> select(t, stratum_i, a_burn, b_prj, c_fire) |> kbl(digits = 1) |> kable_styling()
```

|   t | stratum_i | a_burn | b_prj | c_fire |
|----:|:----------|-------:|------:|-------:|
|   3 | 1         |     10 |  53.8 |   36.8 |

#### EQ35: Other disturbance

$$\Delta C_{DIST,t|PRJ} = \sum_{i=1}^{M} \left(A_{dist,i,t} \times \sum_{j=1}^{J} C_{AB,i,j|BSL}\right) \times \frac{44}{12}$$

Wind, pests and disease are assumed to kill the whole stand in the year
they strike. The harvested biomass stock from equation 3 stood in for
$C_{AB,i,j|BSL}$. The dummy storm felled 5 ha of stratum 2 in year 4.

``` r
storm <- tibble(t = 4, stratum_i = factor(2, levels = 1:2), a_dist = 5) |>
  left_join(biomass, by = "stratum_i") |>
  mutate(c_storm = a_dist * c_ab_bsl * 44 / 12)

storm |> select(t, stratum_i, a_dist, c_ab_bsl, c_storm) |> kbl(digits = 1) |> kable_styling()
```

|   t | stratum_i | a_dist | c_ab_bsl | c_storm |
|----:|:----------|-------:|---------:|--------:|
|   4 | 2         |      5 |     51.2 |   939.4 |

#### EQ36: No logging

Where interviews with surrounding communities, or limited field
sampling, find no illegal logging, the loss is zero.

$$\Delta C_{DIST-IL,t|PRJ} = 0$$

#### EQ37: Illegal logging

$$\Delta C_{DIST-IL,t|PRJ} = \sum_{i=1}^{M} \left(A_{DIST-IL,i} \times \frac{C_{DIST-IL,i,t|PRJ}}{AP_i}\right) \times \left(1 + \frac{V_{EX,INF,j,i|BSL}}{V_{EX,j,i|BSL}}\right) + C_{FUEL} \times \frac{C_{DIST-IL,t|PRJ}}{\sum_{i=1}^{I} C_{EX,i|BSL} \times \frac{44}{12} \times A_i}$$

The first term scales the carbon found in sampled stumps up to the area
that loggers can reach. The second adds fuel emissions in proportion.
The dummy survey covered 3 per cent of a 20 ha access zone in stratum 1
and found stumps worth 2 tCO<sub>2</sub>e. Sampling runs every five
years, so the result was divided by five.

``` r
il <- strata |>
  summarise(inf_ratio = sum(v_ex_inf) / sum(vji_ha_m3), .by = stratum_i) |>
  mutate(a_il = c(20, 0), ap = a_il * 0.03, c_il_plots = c(2, 0), c_il = if_else(ap > 0, a_il * c_il_plots / ap, 0))

c_ex_logged <- pools |> left_join(filter(schedule, parcel_p == 1), by = "stratum_i") |> summarise(sum(c_ex * 44 / 12 * area_ha)) |> pull()

c_illegal <- (sum(il$c_il * (1 + il$inf_ratio)) + fuel$c_fuel[1] * sum(il$c_il) / c_ex_logged) / 5
c_illegal
```

    [1] 13.64265

#### EQ38: Project change

$$\Delta C_{NET,t|PRJ} = \Delta C_{AB,t|PRJ} - (\Delta C_{DIST-FR,t|PRJ} + \Delta C_{DIST,t|PRJ} + \Delta C_{DIST-IL,t|PRJ})$$

``` r
project <- growth |>
  left_join(select(fire, t, c_fire), by = "t") |>
  left_join(select(storm, t, c_storm), by = "t") |>
  mutate(across(c(c_fire, c_storm), \(x) coalesce(x, 0)), c_illegal = c_illegal, c_net_prj = c_ab_prj - (c_fire + c_storm + c_illegal))
```

#### EQ39: Project total

$$\Delta C_{NET|PRJ} = \sum_{t=1}^{t^*} \Delta C_{NET,t|PRJ}$$

``` r
project <- project |> mutate(c_net_prj_total = cumsum(c_net_prj))

project |> head(10) |> kbl(digits = 1) |> kable_styling()
```

|   t | c_ab_prj | c_fire | c_storm | c_illegal | c_net_prj | c_net_prj_total |
|----:|---------:|-------:|--------:|----------:|----------:|----------------:|
|   1 |    226.6 |    0.0 |     0.0 |      13.6 |     213.0 |           213.0 |
|   2 |    453.2 |    0.0 |     0.0 |      13.6 |     439.6 |           652.5 |
|   3 |    679.8 |   36.8 |     0.0 |      13.6 |     629.3 |          1281.8 |
|   4 |    906.4 |    0.0 |   939.4 |      13.6 |     -46.6 |          1235.2 |
|   5 |   1133.0 |    0.0 |     0.0 |      13.6 |    1119.4 |          2354.6 |
|   6 |   1359.6 |    0.0 |     0.0 |      13.6 |    1346.0 |          3700.6 |
|   7 |   1586.2 |    0.0 |     0.0 |      13.6 |    1572.6 |          5273.1 |
|   8 |   1812.8 |    0.0 |     0.0 |      13.6 |    1799.2 |          7072.3 |
|   9 |   2039.4 |    0.0 |     0.0 |      13.6 |    2025.8 |          9098.1 |
|  10 |   2266.0 |    0.0 |     0.0 |      13.6 |    2252.4 |         11350.5 |

# 6. Leakage

Leakage from activity shifting must be zero. The project proponent shows
this with harvest records and management plans for all other land under
their control.

#### Market leakage

Box 2 of the methodology sets the leakage factor $LF_{ME}$. It compares
the merchantable share of biomass in each project stratum, $PMP_i$, with
the share in the forests where logging would move, $PML_{FT}$.

| Merchantable share where logging would move | $LF_{ME}$ |
|:--------------------------------------------|----------:|
| Within 15% of the project stratum           |       0.4 |
| More than 15% below the project stratum     |       0.7 |
| More than 15% above the project stratum     |       0.2 |

The shares below are dummy values. The final factor was weighted by
stratum area.

``` r
leakage <- tibble(stratum_i = factor(1:2), area_ha = c(1800, 1200), pmp = c(0.50, 0.65), pml_ft = 0.50) |>
  mutate(difference = pml_ft / pmp - 1, lf_me = case_when(difference < -0.15 ~ 0.7, difference > 0.15 ~ 0.2, .default = 0.4))

lf_me <- weighted.mean(leakage$lf_me, leakage$area_ha)

leakage |> kbl(digits = 2) |> kable_styling()
```

| stratum_i | area_ha |  pmp | pml_ft | difference | lf_me |
|:----------|--------:|-----:|-------:|-----------:|------:|
| 1         |    1800 | 0.50 |    0.5 |       0.00 |   0.4 |
| 2         |    1200 | 0.65 |    0.5 |      -0.23 |   0.7 |

# 7. Reductions and removals

#### EQ42: Total uncertainty

$$U_{total|LtPF} = \sqrt{U_{|PRJ}^2 + U_{|BSL}^2}$$

Equations 40 and 41 both need the uncertainty from equation 42, so it
was computed first. No deduction applies at or below 0.15. The two
components below are dummy values.

``` r
u_total <- sqrt(0.12^2 + 0.10^2)
u_deduction <- if_else(u_total > 0.15, u_total, 0)

c(lf_me = lf_me, u_total = u_total, u_deduction = u_deduction) |> round(3)
```

          lf_me     u_total u_deduction 
          0.520       0.156       0.156 

#### EQ40: Emission reductions

Verra corrected the brackets of equations 40 and 41 on 4 September 2026
(Verra 2026). The corrected form is as follows.

$$ER_{t^*} = [C_{FUEL} - MIN(0, \Delta C_{NET|BSL,t^*}) + MIN(0, \Delta C_{NET|PRJ})] \times (1 - LF_{ME}) \times (1 - U_{total|LtPF})$$

Credits were computed year by year, so the project term took the annual
change from equation 38. Entering the running total from equation 39
every year would credit the same growth more than once.

``` r
credits <- baseline |>
  select(t, ghg_bsl) |>
  left_join(select(project, t, c_net_prj), by = "t") |>
  left_join(select(fuel, t = harvest_year, c_fuel), by = "t") |>
  mutate(er = (c_fuel - pmin(0, ghg_bsl) + pmin(0, c_net_prj)) * (1 - lf_me) * (1 - u_deduction))
```

#### EQ41: Carbon removals

$$CR_{t^*} = [MAX(0, \Delta C_{NET|PRJ}) - MAX(0, \Delta C_{NET|BSL,t^*})] \times (1 - U_{total|LtPF})$$

``` r
credits <- credits |> mutate(cr = (pmax(0, c_net_prj) - pmax(0, ghg_bsl)) * (1 - u_deduction))

credits |> filter(t %in% c(1:10, 20, 30)) |> kbl(digits = 0) |> kable_styling()
```

|   t | ghg_bsl | c_net_prj | c_fuel |   er |      cr |
|----:|--------:|----------:|-------:|-----:|--------:|
|   1 |   -5574 |       213 |    223 | 2348 |     180 |
|   2 |   -7190 |       440 |    223 | 3002 |     371 |
|   3 |   -8328 |       629 |    223 | 3463 |     531 |
|   4 |   -8991 |       -47 |    223 | 3713 |       0 |
|   5 |   -9176 |      1119 |    223 | 3807 |     945 |
|   6 |   -8885 |      1346 |    223 | 3689 |    1136 |
|   7 |   -8117 |      1573 |    223 | 3378 |    1327 |
|   8 |   -6873 |      1799 |    223 | 2874 |    1518 |
|   9 |   -5152 |      2026 |    223 | 2177 |    1709 |
|  10 |   -2954 |      2252 |    223 | 1286 |    1901 |
|  20 |   65768 |      4518 |    223 |   90 |  -51682 |
|  30 |  184934 |      6784 |    223 |   90 | -150322 |

From year 11, the printed form of equation 26 turned the baseline into a
net gain of carbon. Equation 41 subtracts that gain, so removals fell
below zero.

# 8. Verified Carbon Units

#### EQ43: Removals buffer

$$Bu_{CR,t^*} = [MAX(0, \Delta C_{NET|PRJ}) - MAX(0, \Delta C_{NET|BSL,t^*})] \times NPR_{\%}$$

where $NPR_{\%}$ is the project’s non-permanence risk rating, set here
to a dummy value of 15 per cent.

``` r
credits <- credits |> mutate(bu_cr = (pmax(0, c_net_prj) - pmax(0, ghg_bsl)) * 0.15)
```

#### EQ44: Reductions buffer

$$Bu_{ER,t^*} = [MIN(0, \Delta C_{NET|PRJ}) - MIN(0, \Delta C_{NET|BSL,t^*})] \times NPR_{\%}$$

``` r
credits <- credits |> mutate(bu_er = (pmin(0, c_net_prj) - pmin(0, ghg_bsl)) * 0.15)
```

#### EQ45: Removal credits

$$VCU_{CR,t^*} = CR_{t^*} - Bu_{CR,t^*}$$

``` r
credits <- credits |> mutate(vcu_cr = cr - bu_cr)
```

#### EQ46: Reduction credits

$$VCU_{ER,t^*} = ER_{t^*} - Bu_{ER,t^*}$$

``` r
credits <- credits |> mutate(vcu_er = er - bu_er)

credits |> filter(t %in% c(1:10, 20, 30)) |> select(t, er, bu_er, vcu_er, cr, bu_cr, vcu_cr) |> kbl(digits = 0) |> kable_styling()
```

|   t |   er | bu_er | vcu_er |      cr |  bu_cr |  vcu_cr |
|----:|-----:|------:|-------:|--------:|-------:|--------:|
|   1 | 2348 |   836 |   1512 |     180 |     32 |     148 |
|   2 | 3002 |  1078 |   1924 |     371 |     66 |     305 |
|   3 | 3463 |  1249 |   2214 |     531 |     94 |     437 |
|   4 | 3713 |  1342 |   2371 |       0 |      0 |       0 |
|   5 | 3807 |  1376 |   2430 |     945 |    168 |     777 |
|   6 | 3689 |  1333 |   2356 |    1136 |    202 |     934 |
|   7 | 3378 |  1218 |   2160 |    1327 |    236 |    1091 |
|   8 | 2874 |  1031 |   1843 |    1518 |    270 |    1248 |
|   9 | 2177 |   773 |   1404 |    1709 |    304 |    1405 |
|  10 | 1286 |   443 |    843 |    1901 |    338 |    1563 |
|  20 |   90 |     0 |     90 |  -51682 |  -9187 |  -42495 |
|  30 |   90 |     0 |     90 | -150322 | -26723 | -123600 |

Every credit figure on this page came from dummy inputs and describes no
real project.

# Appendix

### A.1 DataMaid audit

``` r
htmltools::includeHTML("dataMaid_dataset_tidy.html")
```

![](assets/dataMaid_dataset_tidy.png)

``` r
# convert markdown to script.R 
xfun::Rscript_call(knitr::purl, list("index.qmd", output = "VM0010.R", quiet = TRUE))
```

    [1] "VM0010.R"

``` r
# display environment setup
devtools::session_info()
```

    ─ Session info ───────────────────────────────────────────────────────────────
     setting  value
     version  R version 4.4.1 (2024-06-14)
     os       macOS 15.8.3
     system   aarch64, darwin20
     ui       X11
     language (EN)
     collate  en_CA.UTF-8
     ctype    en_CA.UTF-8
     tz       America/Vancouver
     date     2026-12-26
     pandoc   3.14 @ /opt/local/bin/ (via rmarkdown)
     quarto   1.7.33 @ /usr/local/bin/quarto

    ─ Packages ───────────────────────────────────────────────────────────────────
     package      * version  date (UTC) lib source
     animation    * 2.8      2025-08-26 [1] CRAN (R 4.4.1)
     BIOMASS      * 2.2.7    2026-03-11 [1] CRAN (R 4.4.3)
     cachem         1.1.0    2024-05-16 [1] CRAN (R 4.4.1)
     class          7.3-23   2025-01-01 [1] CRAN (R 4.4.1)
     classInt       0.4-11   2025-01-08 [1] CRAN (R 4.4.1)
     cli            3.6.5    2025-04-23 [1] CRAN (R 4.4.1)
     codetools      0.2-20   2024-03-31 [2] CRAN (R 4.4.1)
     data.table     1.18.2.1 2026-01-27 [1] CRAN (R 4.4.3)
     dataMaid     * 1.4.2    2025-04-13 [1] CRAN (R 4.4.1)
     DBI            1.3.0    2026-02-25 [1] CRAN (R 4.4.3)
     DEoptimR       1.1-4    2025-07-27 [1] CRAN (R 4.4.1)
     devtools       2.5.0    2026-03-14 [1] CRAN (R 4.4.3)
     digest         0.6.39   2025-11-19 [1] CRAN (R 4.4.3)
     dplyr        * 1.2.0    2026-02-03 [1] CRAN (R 4.4.3)
     e1071          1.7-17   2025-12-18 [1] CRAN (R 4.4.3)
     ellipsis       0.3.2    2021-04-29 [1] CRAN (R 4.4.1)
     evaluate       1.0.5    2025-08-27 [1] CRAN (R 4.4.1)
     extrafont    * 0.20     2025-09-24 [1] CRAN (R 4.4.1)
     extrafontdb    1.1      2025-09-28 [1] CRAN (R 4.4.1)
     farver         2.1.2    2024-05-13 [1] CRAN (R 4.4.1)
     fastmap        1.2.0    2024-05-15 [1] CRAN (R 4.4.1)
     forcats        1.0.1    2025-09-25 [1] CRAN (R 4.4.1)
     fs             1.6.7    2026-03-06 [1] CRAN (R 4.4.3)
     generics       0.1.4    2025-05-09 [1] CRAN (R 4.4.1)
     ggplot2        4.0.2    2026-02-03 [1] CRAN (R 4.4.3)
     glue           1.8.0    2024-09-30 [1] CRAN (R 4.4.1)
     gridExtra      2.3      2017-09-09 [1] CRAN (R 4.4.1)
     gtable         0.3.6    2024-10-25 [1] CRAN (R 4.4.1)
     haven          2.5.5    2025-05-30 [1] CRAN (R 4.4.1)
     hms            1.1.4    2025-10-17 [1] CRAN (R 4.4.1)
     htmltools    * 0.5.9    2025-12-04 [1] CRAN (R 4.4.3)
     janitor      * 2.2.1    2024-12-22 [1] CRAN (R 4.4.1)
     jsonlite       2.0.0    2025-03-27 [1] CRAN (R 4.4.1)
     kableExtra   * 1.4.0    2024-01-24 [1] CRAN (R 4.4.0)
     KernSmooth     2.23-26  2025-01-01 [1] CRAN (R 4.4.1)
     knitr        * 1.51     2025-12-20 [1] CRAN (R 4.4.3)
     lifecycle      1.0.5    2026-01-08 [1] CRAN (R 4.4.3)
     lubridate      1.9.5    2026-02-04 [1] CRAN (R 4.4.3)
     magrittr       2.0.4    2025-09-12 [1] CRAN (R 4.4.1)
     memoise        2.0.1    2021-11-26 [1] CRAN (R 4.4.0)
     minpack.lm     1.2-4    2023-09-11 [1] CRAN (R 4.4.1)
     openxlsx     * 4.2.8.1  2025-10-31 [1] CRAN (R 4.4.1)
     otel           0.2.0    2025-08-29 [1] CRAN (R 4.4.1)
     pacman         0.5.1    2019-03-11 [1] CRAN (R 4.4.0)
     pander         0.6.6    2025-03-01 [1] CRAN (R 4.4.1)
     pillar         1.11.1   2025-09-17 [1] CRAN (R 4.4.1)
     pkgbuild       1.4.8    2025-05-26 [1] CRAN (R 4.4.1)
     pkgconfig      2.0.3    2019-09-22 [1] CRAN (R 4.4.1)
     pkgload        1.5.0    2026-02-03 [1] CRAN (R 4.4.3)
     proxy          0.4-29   2025-12-29 [1] CRAN (R 4.4.3)
     purrr          1.2.1    2026-01-09 [1] CRAN (R 4.4.3)
     R6             2.6.1    2025-02-15 [1] CRAN (R 4.4.1)
     rappdirs       0.3.4    2026-01-17 [1] CRAN (R 4.4.3)
     RColorBrewer   1.1-3    2022-04-03 [1] CRAN (R 4.4.1)
     Rcpp           1.1.1    2026-01-10 [1] CRAN (R 4.4.3)
     rlang          1.1.7    2026-01-09 [1] CRAN (R 4.4.3)
     rmarkdown      2.30     2025-09-28 [1] CRAN (R 4.4.1)
     robustbase     0.99-7   2026-02-05 [1] CRAN (R 4.4.3)
     rstudioapi     0.18.0   2026-01-16 [1] CRAN (R 4.4.3)
     Rttf2pt1       1.3.14   2025-09-26 [1] CRAN (R 4.4.1)
     S7             0.2.1    2025-11-14 [1] CRAN (R 4.4.3)
     scales         1.4.0    2025-04-24 [1] CRAN (R 4.4.1)
     sessioninfo    1.2.3    2025-02-05 [1] CRAN (R 4.4.1)
     sf             1.1-0    2026-02-24 [1] CRAN (R 4.4.3)
     snakecase      0.11.1   2023-08-27 [1] CRAN (R 4.4.0)
     stringi        1.8.7    2025-03-27 [1] CRAN (R 4.4.1)
     stringr        1.6.0    2025-11-04 [1] CRAN (R 4.4.1)
     svglite        2.2.2    2025-10-21 [1] CRAN (R 4.4.1)
     systemfonts    1.3.2    2026-03-05 [1] CRAN (R 4.4.3)
     terra          1.9-1    2026-03-08 [1] CRAN (R 4.4.3)
     textshaping    1.0.5    2026-03-06 [1] CRAN (R 4.4.3)
     tibble         3.3.1    2026-01-11 [1] CRAN (R 4.4.3)
     tidyr          1.3.2    2025-12-19 [1] CRAN (R 4.4.3)
     tidyselect     1.2.1    2024-03-11 [1] CRAN (R 4.4.0)
     timechange     0.4.0    2026-01-29 [1] CRAN (R 4.4.3)
     tinytex      * 0.58     2025-11-19 [1] CRAN (R 4.4.3)
     units          1.0-1    2026-03-11 [1] CRAN (R 4.4.3)
     usethis        3.2.1    2025-09-06 [1] CRAN (R 4.4.1)
     vctrs          0.7.2    2026-03-21 [1] CRAN (R 4.4.3)
     viridisLite    0.4.3    2026-02-04 [1] CRAN (R 4.4.3)
     withr          3.0.2    2024-10-28 [1] CRAN (R 4.4.1)
     xfun           0.57     2026-03-20 [1] CRAN (R 4.4.3)
     xml2           1.5.2    2026-01-17 [1] CRAN (R 4.4.3)
     yaml           2.3.12   2025-12-10 [1] CRAN (R 4.4.3)
     zip            2.3.3    2025-05-13 [1] CRAN (R 4.4.1)

     [1] /Users/seamus/Library/R/arm64/4.4/library
     [2] /opt/local/Library/Frameworks/R.framework/Versions/4.4-arm64/Resources/library
     * ── Packages attached to the search path.

    ──────────────────────────────────────────────────────────────────────────────

<div id="refs" class="references csl-bib-body hanging-indent"
entry-spacing="0">

<div id="ref-brown2005" class="csl-entry">

Brown, S., T. Pearson, N. Moore, A. Parveen, S. Ambagis, and D. Shoch.
2005. “Impact of Selective Logging on the Carbon Stocks of Tropical
Forests: <span class="nocase">Republic of Congo</span> as a Case Study.”
Cooperative Agreement No. EEM-A-00-03-00006-00. Report submitted to the
United States Agency for International Development.

</div>

<div id="ref-chave2014" class="csl-entry">

Chave, Jérôme, Maxime Réjou-Méchain, Alberto Búrquez, Emmanuel
Chidumayo, Matthew S. Colgan, Welington B. C. Delitti, et al. 2014.
“Improved Allometric Models to Estimate the Aboveground Biomass of
Tropical Trees.” *Global Change Biology* 20 (10): 3177–90.
<https://doi.org/10.1111/gcb.12629>.

</div>

<div id="ref-ipcc2006intro" class="csl-entry">

IPCC. 2006a. “Introduction.” In *2006 IPCC Guidelines for National
Greenhouse Gas Inventories, Volume 2: Energy*. IGES, Japan.
<https://www.ipcc-nggip.iges.or.jp/public/2006gl/pdf/2_Volume2/V2_1_Ch1_Introduction.pdf>.

</div>

<div id="ref-ipcc2006" class="csl-entry">

———. 2006b. “Mobile Combustion.” In *2006 IPCC Guidelines for National
Greenhouse Gas Inventories, Volume 2: Energy*. IGES, Japan.
<https://www.ipcc-nggip.iges.or.jp/public/2006gl/pdf/2_Volume2/V2_3_Ch3_Mobile_Combustion.pdf>.

</div>

<div id="ref-ipcc2019" class="csl-entry">

———. 2019. “2019 Refinement to the 2006 IPCC Guidelines for National
Greenhouse Gas Inventories.” IPCC, Switzerland.
<https://www.ipcc-nggip.iges.or.jp/public/2019rf/index.html>.

</div>

<div id="ref-klvac2009" class="csl-entry">

Klvac, Radomir, and Alois Skoupy. 2009. “Characteristic Fuel Consumption
and Exhaust Emissions in Fully Mechanized Logging Operations.” *Journal
of Forest Research* 14 (6): 328–34.
<https://doi.org/10.1007/s10310-009-0143-7>.

</div>

<div id="ref-krey1Chapter4" class="csl-entry">

Krey, Volker, Hans Lofgren, Toshihiko Masui, Ritu Mathur, Joana Portugal
Pereira, Benjamin Kenneth Sovacool, Maria Virginia Vilariño, et al. n.d.
“1 Chapter 4: Mitigation and Development Pathways in the 2 Near- to
Mid-Term.”

</div>

<div id="ref-verra2025correction" class="csl-entry">

Verra. 2025. “Correction to Versions 1.2–1.4 of VM0010 Methodology for
Improved Forest Management: Conversion from Logged to Protected Forest.”
Verra.
<https://verra.org/wp-content/uploads/2026/09/VM0010_v1.2-1.4_Correction_06112026.pdf>.

</div>

<div id="ref-verra2026corrections" class="csl-entry">

———. 2026. “Corrections and Clarifications to VM0010 Improved Forest
Management: Conversion from Logged to Protected Forest, V1.3 and V1.4.”
Verra.
<https://verra.org/wp-content/uploads/2026/09/VM0010_v1.3-1.4_Corrections_and_Clarifications_09042026.pdf>.

</div>

<div id="ref-winjum1998" class="csl-entry">

Winjum, Jack K., Sandra Brown, and Bernhard Schlamadinger. 1998. “Forest
Harvests and Wood Products: Sources and Sinks of Atmospheric Carbon
Dioxide.” *Forest Science* 44 (2): 272–84.
<https://doi.org/10.1093/forestscience/44.2.272>.

</div>

</div>
