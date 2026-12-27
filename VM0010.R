# _setup.qmd
## -----------------------------------------------------------------------------
#| label: setup
#| include: false
library(dplyr)
library(tidyr)
library(ggplot2)

knitr::opts_chunk$set(
  echo = TRUE, message = FALSE, warning = FALSE,
  error = FALSE, comment = NA)
options(dplyr.summarise.inform = FALSE)

green <- "#4C7A5D"
gold <- "#D9A441"
grey <- "#A9A9A9"
red <- "#B5533C"

num <- function(x, d = 0) format(round(x, d), big.mark = ",", nsmall = d, trim = TRUE)
show_table <- function(x, digits = 2, names = colnames(x)) {
  knitr::kable(x, digits = digits, col.names = names, format.args = list(big.mark = ","), row.names = FALSE)
}
theme_guide <- function() theme_minimal(base_size = 12) + theme(legend.position = "top")

# 02-inventory.qmd
## -----------------------------------------------------------------------------
#| label: stems
# Tree stems from the Smithsonian forest plot at Front Royal, Virginia, dataset scbi_stem1 in the R package allodb
# https://github.com/ropensci/allodb
data(scbi_stem1, package = "allodb")

stems <- scbi_stem1 |>
  as_tibble() |>
  filter(dbh >= 10) |>
  mutate(stratum_i = if_else(genus %in% c("Quercus", "Carya"), 1L, 2L))


## -----------------------------------------------------------------------------
#| label: tbl-stems
#| tbl-cap: "Stems of 10 cm or more in the Virginia dataset, for the eight most common genera"
#| echo: false
stems |> count(stratum_i, genus, sort = TRUE) |> head(8) |>
  show_table(0, c("Stratum", "Genus", "Stems"))


## -----------------------------------------------------------------------------
#| label: plots
set.seed(333)
n_plots <- 50
a_sp <- 0.1

inventory <- expand_grid(stratum_i = 1:2, plot_sp = 1:n_plots, tree_l = 1:30) |>
  group_by(stratum_i) |>
  group_modify(\(plot, key) {
    pool <- stems |> filter(stratum_i == key$stratum_i) |> select(genus, species, family = Family, dbh)
    bind_cols(plot, slice_sample(pool, n = nrow(plot), replace = TRUE))
  }) |>
  ungroup() |>
  mutate(stratum_i = factor(stratum_i), species_j = paste(genus, species))


## -----------------------------------------------------------------------------
#| label: tree-volume
# Global Wood Density Database, supplied with the R package BIOMASS
# https://doi.org/10.5061/dryad.234
species <- distinct(inventory, genus, species, family)
density <- BIOMASS::getWoodDensity(species$genus, species$species, family = species$family, verbose = FALSE)

inventory <- inventory |>
  left_join(select(density, genus, species, d = meanWD), by = c("genus", "species")) |>
  mutate(volume = pi / 4 * (dbh / 100)^2 * 15 * 0.6)


## -----------------------------------------------------------------------------
#| label: tbl-inventory
#| tbl-cap: "First five trees of the example inventory"
#| echo: false
inventory |> select(stratum_i, plot_sp, tree_l, species_j, dbh, d, volume) |> head(5) |>
  show_table(2, c("Stratum", "Plot", "Tree", "Species", "Diameter (cm)", "Wood density (t m^-3^)", "Volume (m^3^)"))


## -----------------------------------------------------------------------------
#| label: fig-diameters
#| fig-cap: "Trees per hectare by diameter class. The dashed line marks the cutting limit of 40 cm."
#| echo: false
#| fig-width: 8
#| fig-height: 4
inventory |>
  mutate(class = floor(dbh / 10) * 10 + 5, stratum = paste("Stratum", stratum_i)) |>
  count(stratum, class) |>
  ggplot(aes(class, n / (n_plots * a_sp))) +
  geom_col(fill = green, width = 9) +
  geom_vline(xintercept = 40, linetype = "dashed") +
  facet_wrap(~stratum) +
  labs(x = "Diameter at breast height (cm)", y = "Trees per hectare") +
  theme_guide()
ggsave("assets/outputs/02-inventory.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: eq1
dbh_min <- 40
merchantable <- inventory |> filter(dbh >= dbh_min)

plot_volume <- merchantable |>
  summarise(v_ji_sp = sum(volume), .by = c(stratum_i, plot_sp, species_j))


## -----------------------------------------------------------------------------
#| label: tbl-eq1
#| tbl-cap: "Merchantable volume by species in the first plots of stratum 1"
#| echo: false
head(plot_volume, 6) |>
  show_table(2, c("Stratum", "Plot", "Species", "Volume (m^3^)"))


## -----------------------------------------------------------------------------
#| label: eq2
stratum_volume <- plot_volume |>
  summarise(v_ji = sum(v_ji_sp / a_sp) / n_plots, .by = c(stratum_i, species_j))


## -----------------------------------------------------------------------------
#| label: tbl-eq2
#| tbl-cap: "Mean merchantable volume of the five largest species in each stratum"
#| echo: false
stratum_volume |> slice_max(v_ji, n = 5, by = stratum_i) |>
  show_table(1, c("Stratum", "Species", "Volume (m^3^ ha^-1^)"))


## -----------------------------------------------------------------------------
#| label: tbl-stratum-volume
#| tbl-cap: "Mean merchantable volume of each stratum, all species together"
#| echo: false
stratum_volume |> summarise(species = n(), v_i = sum(v_ji), .by = stratum_i) |>
  show_table(1, c("Stratum", "Species", "Volume (m^3^ ha^-1^)"))


## -----------------------------------------------------------------------------
#| label: volumes
#| include: false
v <- stratum_volume |> summarise(v = sum(v_ji), .by = stratum_i) |> arrange(stratum_i) |> pull(v)


## -----------------------------------------------------------------------------
#| label: save-inventory
save(inventory, merchantable, stratum_volume, n_plots, a_sp, file = "data/02-inventory.rda")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# 03-harvested-carbon.qmd
## -----------------------------------------------------------------------------
#| label: load
load("data/02-inventory.rda")


## -----------------------------------------------------------------------------
#| label: plan
f_v_inf_hwp <- 0.8

strata <- stratum_volume |>
  mutate(
    v_ex = v_ji * 0.95,
    v_inf = v_ji * 0.05,
    v_ex_inf = v_inf * f_v_inf_hwp,
    v_notex_inf = v_inf * (1 - f_v_inf_hwp))


## -----------------------------------------------------------------------------
#| label: tbl-plan
#| tbl-cap: "Harvest plan volumes for the three largest species in each stratum, dummy data (m^3^ ha^-1^)"
#| echo: false
strata |> slice_max(v_ji, n = 3, by = stratum_i) |> select(stratum_i, species_j, v_ji, v_ex, v_ex_inf, v_notex_inf) |>
  show_table(2, c("Stratum", "Species", "Merchantable", "Felled as timber", "Cleared and used", "Cleared and left"))


## -----------------------------------------------------------------------------
#| label: eq3
# Biomass conversion and expansion factor for removals, temperate hardwoods, 100 to 200 m3 per ha
# 2006 IPCC Guidelines, volume 4, chapter 4, Table 4.5, page 4.51
# https://www.ipcc-nggip.iges.or.jp/public/2006gl/pdf/4_Volume4/V4_04_Ch4_Forest_Land.pdf
bcef_r <- 1.17
cf <- 0.5

strata <- strata |> mutate(c_hb = (v_ex + v_ex_inf) * bcef_r * cf)


## -----------------------------------------------------------------------------
#| label: eq4
strata <- strata |>
  left_join(distinct(merchantable, species_j, d), by = "species_j") |>
  mutate(c_ex = (v_ex + v_ex_inf) * d * cf)


## -----------------------------------------------------------------------------
#| label: tbl-eq4
#| tbl-cap: "Harvested and extracted carbon for the three largest species in each stratum"
#| echo: false
strata |> slice_max(v_ji, n = 3, by = stratum_i) |> select(stratum_i, species_j, v_ex, d, c_hb, c_ex) |>
  show_table(2, c("Stratum", "Species", "Timber (m^3^ ha^-1^)", "Wood density (t m^-3^)", "Harvested (tC ha^-1^)", "Extracted (tC ha^-1^)"))


## -----------------------------------------------------------------------------
#| label: eq6
# Logging damage in Appalachian hardwood stands, Lamson et al. (1985), Table 1, page 118
# https://doi.org/10.1093/njaf/2.4.117
# Destroyed plus bent or leaning volume over marked volume (cubic feet per acre)
f_rsd <- round((53 + 33) / 640, 2)

strata <- strata |> mutate(c_rsd = c_ex * f_rsd)


## -----------------------------------------------------------------------------
#| label: eq7
strata <- strata |> mutate(c_nothb_inf = v_notex_inf * bcef_r * cf)


## -----------------------------------------------------------------------------
#| label: eq5
slash <- strata |>
  summarise(
    c_hb = sum(c_hb), c_ex = sum(c_ex), c_rsd = sum(c_rsd), c_nothb_inf = sum(c_nothb_inf),
    c_dwslash = sum(c_hb - c_ex + c_rsd + c_nothb_inf), .by = stratum_i)


## -----------------------------------------------------------------------------
#| label: tbl-eq5
#| tbl-cap: "Harvested carbon and logging slash in each stratum (tC ha^-1^)"
#| echo: false
slash |>
  show_table(1, c("Stratum", "Harvested", "Extracted", "Damaged", "Cleared and left", "Total slash"))


## -----------------------------------------------------------------------------
#| label: fig-slash
#| fig-cap: "Carbon moved by logging in each stratum, by where it ends up."
#| echo: false
#| fig-width: 8
#| fig-height: 4
slash |>
  transmute(
    stratum = paste("Stratum", stratum_i),
    `Extracted logs` = c_ex,
    `Branches and tops` = c_hb - c_ex,
    `Damaged trees` = c_rsd,
    `Cleared trees` = c_nothb_inf) |>
  pivot_longer(-stratum) |>
  ggplot(aes(stratum, value, fill = name)) +
  geom_col(width = 0.5) +
  scale_fill_manual(values = c("Extracted logs" = green, "Branches and tops" = gold, "Damaged trees" = red, "Cleared trees" = grey)) +
  labs(x = NULL, y = "Carbon (tC per ha)", fill = NULL) +
  theme_guide()
ggsave("assets/outputs/03-harvested-carbon.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: save-harvest
save(strata, slash, bcef_r, cf, file = "data/03-harvested-carbon.rda")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# 04-wood-products.qmd
## -----------------------------------------------------------------------------
#| label: load
load("data/03-harvested-carbon.rda")


## -----------------------------------------------------------------------------
#| label: fractions
# Wood waste for developed countries, short-lived fractions and temperate oxidised fractions, VM0010 v1.4, section 9.1, page 69
# https://verra.org/wp-content/uploads/2024/10/VM0010_IFM_LtPF_v1.4_Clean_10282024.pdf
products <- tibble(
  product_k = c("Sawnwood", "Wood-based panels", "Other industrial roundwood", "Paper and paperboard"),
  share = c(0.60, 0.20, 0.15, 0.05),
  ww = 0.19,
  slf = c(0.12, 0.06, 0.18, 0.24),
  of = c(0.62, 0.86, 0.98, 0.62))


## -----------------------------------------------------------------------------
#| label: tbl-inputs
#| tbl-cap: "Share of timber and carbon fractions for each product class"
#| echo: false
products |>
  show_table(2, c("Product", "Share of timber", "Wood waste", "Short-lived", "Oxidised in 3 to 100 years"))


## -----------------------------------------------------------------------------
#| label: eq8
hwp <- strata |>
  summarise(c_ex = sum(c_ex), .by = stratum_i) |>
  expand_grid(products) |>
  mutate(c_ex_k = c_ex * share)


## -----------------------------------------------------------------------------
#| label: eq9
hwp <- hwp |> mutate(c_wp0 = c_ex_k * (ww + slf))


## -----------------------------------------------------------------------------
#| label: eq10
hwp <- hwp |> mutate(c_wp = c_ex_k - c_wp0)


## -----------------------------------------------------------------------------
#| label: eq11
hwp <- hwp |> mutate(c_wp100 = c_wp * of)


## -----------------------------------------------------------------------------
#| label: tbl-eq11
#| tbl-cap: "Carbon in wood products by class (tC ha^-1^)"
#| echo: false
hwp |> select(stratum_i, product_k, c_ex_k, c_wp0, c_wp, c_wp100) |>
  show_table(2, c("Stratum", "Product", "Extracted", "Lost at harvest", "Entering products", "Released later"))


## -----------------------------------------------------------------------------
#| label: pools
pools <- hwp |>
  summarise(c_ex = sum(c_ex_k), c_wp0 = sum(c_wp0), c_wp = sum(c_wp), c_wp100 = sum(c_wp100), .by = stratum_i) |>
  left_join(select(slash, stratum_i, c_dwslash), by = "stratum_i")


## -----------------------------------------------------------------------------
#| label: tbl-pools
#| tbl-cap: "Wood products and logging slash by stratum (tC ha^-1^)"
#| echo: false
pools |>
  show_table(2, c("Stratum", "Extracted", "Lost at harvest", "Entering products", "Released later", "Logging slash"))


## -----------------------------------------------------------------------------
#| label: fig-products
#| fig-cap: "Fate of the extracted carbon in each stratum."
#| echo: false
#| fig-width: 8
#| fig-height: 4
pools |>
  transmute(
    stratum = paste("Stratum", stratum_i),
    `Lost at harvest` = c_wp0,
    `Released in 3 to 100 years` = c_wp100,
    `Held permanently` = c_wp - c_wp100) |>
  pivot_longer(-stratum) |>
  ggplot(aes(stratum, value, fill = name)) +
  geom_col(width = 0.5) +
  scale_fill_manual(values = c("Lost at harvest" = red, "Released in 3 to 100 years" = gold, "Held permanently" = green)) +
  labs(x = NULL, y = "Carbon (tC per ha)", fill = NULL) +
  theme_guide()
ggsave("assets/outputs/04-wood-products.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: save-products
save(pools, file = "data/04-wood-products.rda")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# 05-fuel-emissions.qmd
## -----------------------------------------------------------------------------
#| label: load
load("data/03-harvested-carbon.rda")


## -----------------------------------------------------------------------------
#| label: schedule
schedule <- expand_grid(parcel_p = 1:30, stratum_i = factor(1:2)) |>
  mutate(area_ha = if_else(stratum_i == "1", 60, 40), harvest_year = parcel_p)

logged <- schedule |>
  left_join(summarise(strata, v_ex = sum(v_ex), .by = stratum_i), by = "stratum_i") |>
  summarise(volume_m3 = sum(v_ex * area_ha), area_ha = sum(area_ha), .by = harvest_year)


## -----------------------------------------------------------------------------
#| label: tbl-schedule
#| tbl-cap: "Volume and area logged in the first three years, dummy data"
#| echo: false
head(logged, 3) |>
  show_table(0, c("Year", "Volume (m^3^)", "Area (ha)"))


## -----------------------------------------------------------------------------
#| label: eq47-48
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
round(c(ef_fuel = ef_fuel, ef_road = ef_road), 3)


## -----------------------------------------------------------------------------
#| label: eq13
# Harvester fuel use, 1.28 to 1.73 L per m3, VM0010 v1.4, Table A4, page 90
# https://verra.org/wp-content/uploads/2024/10/VM0010_IFM_LtPF_v1.4_Clean_10282024.pdf
fuel <- logged |> mutate(e_harvest = 1.28 / 1000 * ef_fuel * volume_m3)


## -----------------------------------------------------------------------------
#| label: eq14
fuel <- fuel |> mutate(e_hauling = 1 / 1000 * ef_fuel * volume_m3)


## -----------------------------------------------------------------------------
#| label: eq15
fuel <- fuel |> mutate(n_trucks = volume_m3 / 30)


## -----------------------------------------------------------------------------
#| label: eq16
fuel <- fuel |> mutate(km_total = 50 * n_trucks * 2)


## -----------------------------------------------------------------------------
#| label: eq17
fuel <- fuel |> mutate(e_transport = km_total / 2000 * ef_road)


## -----------------------------------------------------------------------------
#| label: eq18
# Sawmill electricity demand, New Zealand, 26 to 41 kWh per m3, VM0010 v1.4, Table A5, page 91
# https://verra.org/wp-content/uploads/2024/10/VM0010_IFM_LtPF_v1.4_Clean_10282024.pdf
fuel <- fuel |> mutate(q_processing = volume_m3 * 26)


## -----------------------------------------------------------------------------
#| label: eq19
fuel <- fuel |> mutate(e_processing = q_processing * 0.0005)


## -----------------------------------------------------------------------------
#| label: eq20
generator <- fuel |> transmute(harvest_year, q_processing, pr_kw = q_processing / 2000)


## -----------------------------------------------------------------------------
#| label: eq21
# Diesel generator fuel use at full load, kL per hour, VM0010 v1.4, Table A3, page 89
# https://verra.org/wp-content/uploads/2024/10/VM0010_IFM_LtPF_v1.4_Clean_10282024.pdf
table_a3 <- tibble(size_kw = c(20, 40, 60, 100, 125, 150, 200, 300, 500), fc_full = c(0.006, 0.015, 0.018, 0.028, 0.034, 0.041, 0.055, 0.081, 0.135))

generator <- generator |>
  left_join(table_a3, by = join_by(closest(pr_kw <= size_kw))) |>
  mutate(e_generator = fc_full * 2000 * ef_fuel)


## -----------------------------------------------------------------------------
#| label: tbl-eq21
#| tbl-cap: "Generator that could power the mill in the first year"
#| echo: false
head(generator, 1) |>
  show_table(3, c("Year", "Electricity (kWh)", "Power needed (kW)", "Generator size (kW)", "Fuel (kL h^-1^)", "Emissions (tCO~2~e)"))


## -----------------------------------------------------------------------------
#| label: eq12
fuel <- fuel |> mutate(c_fuel = e_harvest + e_hauling + e_transport + e_processing)


## -----------------------------------------------------------------------------
#| label: tbl-eq12
#| tbl-cap: "Fuel emissions by source in each year (tCO~2~e)"
#| echo: false
fuel |> select(e_harvest, e_hauling, e_transport, e_processing, c_fuel) |> head(1) |>
  show_table(1, c("Harvesting", "Hauling", "Transport", "Processing", "Total"))


## -----------------------------------------------------------------------------
#| label: fig-fuel
#| fig-cap: "Yearly fuel emissions by source."
#| echo: false
#| fig-width: 8
#| fig-height: 4
fuel |>
  head(1) |>
  select(Harvesting = e_harvest, Hauling = e_hauling, Transport = e_transport, Processing = e_processing) |>
  pivot_longer(everything()) |>
  ggplot(aes(reorder(name, -value), value)) +
  geom_col(fill = green, width = 0.55) +
  labs(x = NULL, y = expression("Emissions (t" * CO[2] * "e a year)")) +
  theme_guide()
ggsave("assets/outputs/05-fuel-emissions.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: save-fuel
save(schedule, fuel, gwp, file = "data/05-fuel-emissions.rda")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# 06-baseline.qmd
## -----------------------------------------------------------------------------
#| label: load
load("data/04-wood-products.rda")
load("data/05-fuel-emissions.rda")
load("data/03-harvested-carbon.rda")


## -----------------------------------------------------------------------------
#| label: ages
ages <- schedule |>
  expand_grid(t = 1:30) |>
  filter(harvest_year <= t) |>
  mutate(age = t - harvest_year + 1) |>
  left_join(pools, by = "stratum_i")


## -----------------------------------------------------------------------------
#| label: eq22
# Aboveground net biomass growth in natural forests, 2019 Refinement, volume 4, chapter 4, Table 4.9, page 4.37
# https://www.ipcc-nggip.iges.or.jp/public/2019rf/index.html
rgr <- 2.09 * cf
years <- tibble(t = 1:30, c_rg = rgr * t)


## -----------------------------------------------------------------------------
#| label: eq26
regrowth <- ages |>
  summarise(area_cum = sum(area_ha), .by = t) |>
  left_join(years, by = "t") |>
  mutate(net_rg = area_cum * c_rg, one_year = area_cum * rgr)


## -----------------------------------------------------------------------------
#| label: tbl-eq26
#| tbl-cap: "Yearly regrowth gain under two versions of the methodology (tC)"
#| echo: false
regrowth |> filter(t %in% c(1, 5, 10, 20, 30)) |>
  show_table(0, c("Year", "Area logged so far (ha)", "Regrowth (tC ha^-1^)", "Gain, version 1.4", "Gain, version 1.3"))


## -----------------------------------------------------------------------------
#| label: eq23
net_1 <- ages |>
  filter(age == 1) |>
  summarise(net_1 = sum(area_ha * (c_dwslash / 10 + c_wp0 + c_wp100 / 20)), .by = t)


## -----------------------------------------------------------------------------
#| label: eq24
net_2_10 <- ages |>
  filter(between(age, 2, 10)) |>
  summarise(net_2_10 = sum(area_ha * (c_dwslash / 10 + c_wp100 / 20)), .by = t)


## -----------------------------------------------------------------------------
#| label: eq25
net_11_20 <- ages |>
  filter(between(age, 11, 20)) |>
  summarise(net_11_20 = sum(area_ha * c_wp100 / 20), .by = t)


## -----------------------------------------------------------------------------
#| label: eq27
baseline <- net_1 |>
  left_join(net_2_10, by = "t") |>
  left_join(net_11_20, by = "t") |>
  left_join(select(regrowth, t, net_rg), by = "t") |>
  mutate(across(everything(), \(x) coalesce(x, 0)), c_net_bsl = -net_1 - net_2_10 - net_11_20 + net_rg)


## -----------------------------------------------------------------------------
#| label: eq28
baseline <- baseline |> mutate(ghg_bsl = c_net_bsl * 44 / 12)


## -----------------------------------------------------------------------------
#| label: tbl-eq28
#| tbl-cap: "Baseline losses and gains by project year"
#| echo: false
baseline |> filter(t %in% c(1:3, 5, 10:12, 20, 30)) |>
  show_table(0, c("Year", "First year (tC)", "Years 2 to 10 (tC)", "Years 11 to 20 (tC)", "Regrowth (tC)", "Net change (tC)", "Net change (tCO~2~e)"))


## -----------------------------------------------------------------------------
#| label: fig-baseline
#| fig-cap: "Net change in baseline carbon by project year. Values below zero are losses."
#| echo: false
#| fig-width: 8
#| fig-height: 4
ggplot(baseline, aes(t, ghg_bsl)) +
  geom_col(fill = green) +
  geom_hline(yintercept = 0) +
  scale_y_continuous(labels = scales::comma) +
  labs(x = "Project year", y = expression("Net change (t" * CO[2] * "e a year)")) +
  theme_guide()
ggsave("assets/outputs/06-baseline.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: save-baseline
save(baseline, ages, file = "data/06-baseline.rda")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# 07-project.qmd
## -----------------------------------------------------------------------------
#| label: load
load("data/02-inventory.rda")
load("data/03-harvested-carbon.rda")
load("data/04-wood-products.rda")
load("data/05-fuel-emissions.rda")
load("data/06-baseline.rda")


## -----------------------------------------------------------------------------
#| label: eq29
# Biomass equations for trees outside the tropics, R package allodb
# https://doi.org/10.1111/2041-210X.13756
site <- c(-78.1454, 38.8935)

monitoring <- merchantable |>
  mutate(t1 = dbh, t2 = dbh + 0.3 * 5) |>
  pivot_longer(c(t1, t2), names_to = "event", values_to = "dbh_t") |>
  mutate(agb_t = allodb::get_biomass(dbh = dbh_t, genus = genus, species = species, coords = site) / 1000)

plot_species <- monitoring |>
  summarise(c_ab = sum(agb_t * cf), .by = c(event, stratum_i, plot_sp, species_j))


## -----------------------------------------------------------------------------
#| label: tbl-eq29
#| tbl-cap: "Aboveground carbon by species in the first plots of stratum 1 (tC)"
#| echo: false
plot_species |> pivot_wider(names_from = event, values_from = c_ab) |> head(6) |>
  show_table(2, c("Stratum", "Plot", "Species", "First measurement", "Second measurement"))


## -----------------------------------------------------------------------------
#| label: eq30
plot_total <- plot_species |> summarise(c_ab = sum(c_ab), .by = c(event, stratum_i, plot_sp))


## -----------------------------------------------------------------------------
#| label: eq31
stratum_mean <- plot_total |>
  summarise(c_ab_ha = sum(c_ab / a_sp) / n_plots, .by = c(event, stratum_i)) |>
  pivot_wider(names_from = event, values_from = c_ab_ha)


## -----------------------------------------------------------------------------
#| label: tbl-eq31
#| tbl-cap: "Mean aboveground carbon at each measurement (tC ha^-1^)"
#| echo: false
mutate(stratum_mean, growth = (t2 - t1) / 5) |>
  show_table(2, c("Stratum", "First measurement", "Second measurement", "Growth per year"))


## -----------------------------------------------------------------------------
#| label: eq32
growth <- ages |>
  left_join(mutate(stratum_mean, growth_ha = (t2 - t1) / 5), by = "stratum_i") |>
  summarise(c_ab_prj = sum(area_ha * growth_ha) * 44 / 12, .by = t)


## -----------------------------------------------------------------------------
#| label: eq33-34
biomass <- strata |>
  summarise(b_prj = sum(v_ex * bcef_r), c_ab_bsl = sum(c_hb), .by = stratum_i)

# Combustion factor, all other temperate forests, and methane factor, extra tropical forest
# 2019 Refinement, volume 4, chapter 2, Tables 2.6 and 2.5, pages 2.55 and 2.54
# https://www.ipcc-nggip.iges.or.jp/public/2019rf/index.html
fire <- tibble(t = 3, stratum_i = factor(1, levels = 1:2), a_burn = 10) |>
  left_join(biomass, by = "stratum_i") |>
  mutate(c_fire = a_burn * b_prj * 0.45 * 4.7 * 1e-3 * gwp[["ch4"]])


## -----------------------------------------------------------------------------
#| label: tbl-eq33
#| tbl-cap: "Fire emissions in year 3, dummy data"
#| echo: false
fire |> select(t, stratum_i, a_burn, b_prj, c_fire) |>
  show_table(1, c("Year", "Stratum", "Area burnt (ha)", "Biomass exposed (t ha^-1^)", "Emissions (tCO~2~e)"))


## -----------------------------------------------------------------------------
#| label: eq35
storm <- tibble(t = 4, stratum_i = factor(2, levels = 1:2), a_dist = 5) |>
  left_join(biomass, by = "stratum_i") |>
  mutate(c_storm = a_dist * c_ab_bsl * 44 / 12)


## -----------------------------------------------------------------------------
#| label: tbl-eq35
#| tbl-cap: "Storm losses in year 4, dummy data"
#| echo: false
storm |> select(t, stratum_i, a_dist, c_ab_bsl, c_storm) |>
  show_table(1, c("Year", "Stratum", "Area felled (ha)", "Carbon stock (tC ha^-1^)", "Loss (tCO~2~e)"))


## -----------------------------------------------------------------------------
#| label: eq37
il <- strata |>
  summarise(inf_ratio = sum(v_ex_inf) / sum(v_ex), .by = stratum_i) |>
  arrange(stratum_i) |>
  mutate(a_il = c(20, 0), ap = a_il * 0.03, c_il_plots = c(2, 0), c_il = if_else(ap > 0, a_il * c_il_plots / ap, 0))

c_ex_logged <- pools |>
  left_join(filter(schedule, parcel_p == 1), by = "stratum_i") |>
  summarise(sum(c_ex * 44 / 12 * area_ha)) |>
  pull()

c_illegal <- (sum(il$c_il * (1 + il$inf_ratio)) + fuel$c_fuel[1] * sum(il$c_il) / c_ex_logged) / 5
round(c_illegal, 2)


## -----------------------------------------------------------------------------
#| label: eq38
project <- growth |>
  left_join(select(fire, t, c_fire), by = "t") |>
  left_join(select(storm, t, c_storm), by = "t") |>
  mutate(
    across(c(c_fire, c_storm), \(x) coalesce(x, 0)),
    c_illegal = c_illegal,
    c_net_prj = c_ab_prj - (c_fire + c_storm + c_illegal))


## -----------------------------------------------------------------------------
#| label: eq39
project <- project |> mutate(c_net_prj_total = cumsum(c_net_prj))


## -----------------------------------------------------------------------------
#| label: tbl-eq39
#| tbl-cap: "Growth, losses and net change in the project scenario, dummy data (tCO~2~e)"
#| echo: false
project |> filter(t %in% c(1:5, 10, 20, 30)) |>
  show_table(0, c("Year", "Growth", "Fire", "Storm", "Illegal logging", "Net change", "Total since the start"))


## -----------------------------------------------------------------------------
#| label: fig-project
#| fig-cap: "Net change in the project scenario by year. The storm in year 4 outweighed growth."
#| echo: false
#| fig-width: 8
#| fig-height: 4
ggplot(project, aes(t, c_net_prj)) +
  geom_col(fill = green) +
  geom_hline(yintercept = 0) +
  scale_y_continuous(labels = scales::comma) +
  labs(x = "Project year", y = expression("Net change (t" * CO[2] * "e a year)")) +
  theme_guide()
ggsave("assets/outputs/07-project.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: save-project
save(project, plot_total, file = "data/07-project.rda")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# 08-reductions.qmd
## -----------------------------------------------------------------------------
#| label: load
load("data/02-inventory.rda")
load("data/03-harvested-carbon.rda")
load("data/05-fuel-emissions.rda")
load("data/06-baseline.rda")
load("data/07-project.rda")


## -----------------------------------------------------------------------------
#| label: leakage
# Biomass equations for trees outside the tropics, R package allodb
# https://doi.org/10.1111/2041-210X.13756
shares <- inventory |>
  mutate(
    agb_t = allodb::get_biomass(dbh = dbh, genus = genus, species = species, coords = c(-78.1454, 38.8935)) / 1000,
    merchantable_t = if_else(dbh >= 40, volume * d, 0)) |>
  summarise(pmp = sum(merchantable_t) / sum(agb_t), .by = stratum_i)

leakage <- schedule |>
  summarise(area_ha = sum(area_ha), .by = stratum_i) |>
  left_join(shares, by = "stratum_i") |>
  mutate(
    pml_ft = 0.35,
    difference = pml_ft / pmp - 1,
    lf_me = case_when(difference < -0.15 ~ 0.7, difference > 0.15 ~ 0.2, .default = 0.4))

lf_me <- weighted.mean(leakage$lf_me, leakage$area_ha)


## -----------------------------------------------------------------------------
#| label: tbl-leakage
#| tbl-cap: "Leakage factor of each stratum"
#| echo: false
leakage |>
  show_table(2, c("Stratum", "Area (ha)", "Share in project", "Share elsewhere", "Difference", "Leakage factor"))


## -----------------------------------------------------------------------------
#| label: eq42
plot_values <- expand_grid(stratum_i = factor(1:2), plot_sp = 1:n_plots) |>
  left_join(summarise(merchantable, baseline = sum(volume) * bcef_r * cf / a_sp, .by = c(stratum_i, plot_sp)), by = c("stratum_i", "plot_sp")) |>
  left_join(
    plot_total |>
      pivot_wider(names_from = event, values_from = c_ab) |>
      transmute(stratum_i, plot_sp, project = (t2 - t1) / a_sp),
    by = c("stratum_i", "plot_sp")) |>
  mutate(across(c(baseline, project), \(x) coalesce(x, 0)))

uncertainty <- plot_values |>
  pivot_longer(c(baseline, project), names_to = "scenario") |>
  summarise(mean = mean(value), half_width = qt(0.975, n() - 1) * sd(value) / sqrt(n()), .by = c(scenario, stratum_i)) |>
  left_join(select(leakage, stratum_i, area_ha), by = "stratum_i") |>
  summarise(u = sqrt(sum((area_ha * half_width)^2)) / sum(area_ha * mean), .by = scenario)

u_total <- sqrt(sum(uncertainty$u^2))
u_deduction <- if_else(u_total > 0.15, u_total, 0)


## -----------------------------------------------------------------------------
#| label: tbl-eq42
#| tbl-cap: "Uncertainty of each scenario from the sample plots, as a fraction of the mean"
#| echo: false
bind_rows(uncertainty, tibble(scenario = "total", u = u_total)) |> mutate(scenario = tools::toTitleCase(scenario)) |>
  show_table(3, c("Scenario", "Uncertainty"))


## -----------------------------------------------------------------------------
#| label: eq40-41
credits <- baseline |>
  select(t, ghg_bsl) |>
  left_join(select(project, t, c_net_prj), by = "t") |>
  left_join(select(fuel, t = harvest_year, c_fuel), by = "t") |>
  mutate(
    er = (c_fuel - pmin(0, ghg_bsl) + pmin(0, c_net_prj)) * (1 - lf_me) * (1 - u_deduction),
    cr = (pmax(0, c_net_prj) - pmax(0, ghg_bsl)) * (1 - u_deduction))


## -----------------------------------------------------------------------------
#| label: tbl-eq40
#| tbl-cap: "Emission reductions and removals by project year, dummy data (tCO~2~e)"
#| echo: false
credits |> filter(t %in% c(1:5, 8:10, 20, 30)) |>
  show_table(0, c("Year", "Baseline change", "Project change", "Fuel avoided", "Emission reductions", "Removals"))


## -----------------------------------------------------------------------------
#| label: fig-reductions
#| fig-cap: "Emission reductions and removals in the first ten project years."
#| echo: false
#| fig-width: 8
#| fig-height: 4
credits |>
  filter(t <= 10) |>
  select(t, `Emission reductions` = er, Removals = cr) |>
  pivot_longer(-t) |>
  ggplot(aes(factor(t), value, fill = name)) +
  geom_col(position = "dodge", width = 0.7) +
  geom_hline(yintercept = 0) +
  scale_fill_manual(values = c(`Emission reductions` = green, Removals = gold)) +
  scale_y_continuous(labels = scales::comma) +
  labs(x = "Project year", y = expression("t" * CO[2] * "e a year"), fill = NULL) +
  theme_guide()
ggsave("assets/outputs/08-reductions.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: save-credits
save(credits, file = "data/08-reductions.rda")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# 09-credits.qmd
## -----------------------------------------------------------------------------
#| label: load
load("data/08-reductions.rda")


## -----------------------------------------------------------------------------
#| label: eq43
npr <- 0.15

credits <- credits |> mutate(bu_cr = (pmax(0, c_net_prj) - pmax(0, ghg_bsl)) * npr)


## -----------------------------------------------------------------------------
#| label: eq44
credits <- credits |> mutate(bu_er = (pmin(0, c_net_prj) - pmin(0, ghg_bsl)) * npr)


## -----------------------------------------------------------------------------
#| label: eq45
credits <- credits |> mutate(vcu_cr = cr - bu_cr)


## -----------------------------------------------------------------------------
#| label: eq46
credits <- credits |> mutate(vcu_er = er - bu_er)


## -----------------------------------------------------------------------------
#| label: tbl-eq46
#| tbl-cap: "Results, buffer and credits by project year, dummy data (tCO~2~e)"
#| echo: false
credits |> filter(t %in% c(1:5, 8:10, 20, 30)) |> select(t, er, bu_er, vcu_er, cr, bu_cr, vcu_cr) |>
  show_table(0, c("Year", "Reductions", "Reductions buffer", "Reduction credits", "Removals", "Removals buffer", "Removal credits"))


## -----------------------------------------------------------------------------
#| label: fig-credits
#| fig-cap: "Verified Carbon Units in the first eight project years."
#| echo: false
#| fig-width: 8
#| fig-height: 4
credits |>
  filter(t <= 8) |>
  select(t, Reductions = vcu_er, Removals = vcu_cr) |>
  pivot_longer(-t) |>
  ggplot(aes(factor(t), value, fill = name)) +
  geom_col() +
  geom_hline(yintercept = 0) +
  scale_fill_manual(values = c(Reductions = green, Removals = gold)) +
  scale_y_continuous(labels = scales::comma) +
  labs(x = "Project year", y = expression("Credits (t" * CO[2] * "e a year)"), fill = NULL) +
  theme_guide()
ggsave("assets/outputs/09-credits.png", width = 6, height = 4, dpi = 110)


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

# appendix.qmd
## -----------------------------------------------------------------------------
#| label: load
load("data/02-inventory.rda")


## -----------------------------------------------------------------------------
#| label: audit
audit <- inventory |>
  summarise(across(everything(), list(
    missing = \(x) as.character(sum(is.na(x))),
    distinct = \(x) as.character(n_distinct(x)),
    minimum = \(x) if (is.numeric(x)) as.character(round(min(x), 2)) else "",
    maximum = \(x) if (is.numeric(x)) as.character(round(max(x), 2)) else ""),
    .names = "{.col}__{.fn}")) |>
  pivot_longer(everything(), names_to = c("variable", ".value"), names_sep = "__")


## -----------------------------------------------------------------------------
#| label: tbl-audit
#| tbl-cap: "Missing values, distinct values and range of each tree variable"
#| echo: false
audit |>
  show_table(2, c("Variable", "Missing", "Distinct", "Minimum", "Maximum"))


## -----------------------------------------------------------------------------
#| label: script
#| results: hide
chapters <- c("_setup.qmd", list.files(pattern = "^0[2-9]-.*[.]qmd$"), "appendix.qmd")

code <- lapply(chapters, \(chapter) {
  script <- tempfile(fileext = ".R")
  xfun::Rscript_call(knitr::purl, list(chapter, output = script, quiet = TRUE))
  c(paste("#", chapter), readLines(script))
})
writeLines(unlist(code), "VM0010.R")


## -----------------------------------------------------------------------------
#| label: runtime
sessionInfo()

