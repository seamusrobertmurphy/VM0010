## ----setup--------------------------------------------------------------------
#| warning: false
#| message: false
#| error: false
#| include: false
#| echo: false

#install.packages("easypackages")
pacman::p_load(
  "animation",
  "BIOMASS",
  "dataMaid",
  "dplyr",
  "extrafont",
  "htmltools",
  "janitor",
  "kableExtra",
  "knitr",
  "openxlsx",
  "tinytex")

knitr::opts_chunk$set(
            echo = TRUE, 
            message = FALSE, 
            warning = FALSE,
            error = TRUE, 
            comment = NA, 
            tidy.opts = list(width.cutoff = 60))

options(htmltools.dir.version = FALSE, htmltools.preserve.raw = FALSE)
sf::sf_use_s2(use_s2 = FALSE)


## div.column {
##     display: inline-block;
##     vertical-align: top;
##     width: 50%;
## }
## 
## #TOC::before {
##   content: "";
##   display: block;
##   height: 50px;
##   width: 200px;
##   background-image: url(https://verra.org/wp-content/uploads/2024/11/VCS-overview-300x254-1.webp);
##   background-size: contain;
##   background-position: center;
##   background-position: 50% 50%;
##   padding-top: 5px !important;
##   background-repeat: no-repeat;
## }

## ----dummy-import-------------------------------------------------------------
#| warning: false
#| message: false
#| error: false
#| echo: true

set.seed(333)
dataset_raw <- openxlsx::read.xlsx("./assets/dataset_raw.xlsx")
write.csv(dataset_raw, "./assets/dataset_tidy.csv", row.names = FALSE)
dataset_tidy <- read.csv("./assets/dataset_tidy.csv")
dataset_tidy |> kbl() |> kable_styling()


## ----dummy-audit--------------------------------------------------------------
#| warning: false
#| message: false
#| error: false
#| eval: false
#| echo: true

# str(dataset_tidy)
# dplyr::count(dataset_tidy, Species..j.)
# 
# saveHTML(dataMaid::makeDataReport(
#   dataset_tidy,
#   output = "html",
#   codebook = TRUE,
#   onlyProblematic = TRUE,
#   visuals = setVisuals(all = "basicVisual"),
#   replace = TRUE
#   )
# ) # output "dataMaid_dataset_tidy.html" shown in Appendix A.1


## ----dummy-audit-quiet--------------------------------------------------------
#| warning: false
#| message: false
#| error: false
#| eval: true
#| echo: false

str(dataset_tidy)
dplyr::count(dataset_tidy, Species..j.)


## ----dummy-audit-tidy---------------------------------------------------------
#| warning: false
#| message: false
#| error: false
#| eval: true
#| echo: true

data.table::setnames(dataset_tidy, old = "Stratum..i.", new = "stratum_i", skip_absent = TRUE)
data.table::setnames(dataset_tidy, old = "Species..j.", new = "species_j", skip_absent = TRUE)
data.table::setnames(dataset_tidy, old = "Plot..sp.", new = "plot_sp", skip_absent = TRUE)
data.table::setnames(dataset_tidy, old = "Tree..l.", new = "tree_l", skip_absent = TRUE)
data.table::setnames(dataset_tidy, old = "Volume..V_.l.j.I.sp..", new = "volume", skip_absent = TRUE)
dataset_tidy$species_j[dataset_tidy$species_j == "sp4"] <- "Sp4"
dataset_tidy$species_j  = as.factor(dataset_tidy$species_j)
dataset_tidy$stratum_i  = as.factor(dataset_tidy$stratum_i)


## ----dummy-audit-save---------------------------------------------------------
#| warning: false
#| message: false
#| error: false
#| eval: true
#| echo: true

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


## ----eq1----------------------------------------------------------------------
#| warning: false
#| message: false
#| error: false
#| eval: true
#| echo: true

dataset_tidy = dataset_tidy |>
  group_by(species_j, stratum_i, plot_sp) |>
  mutate(vji_sp_m3 = sum(volume))

# compute new variable 'vji_sp_m3'
data.table::setDT(dataset_tidy)[, .(
  vji_sp_m3 = sum(volume)
  ),
  by = .(stratum_i, plot_sp, species_j)
] |> kbl() |> kable_styling()


## ----eq2----------------------------------------------------------------------
#| warning: false
#| message: false
#| error: false
#| eval: true
#| echo: true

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


## ----eq3----------------------------------------------------------------------
#| warning: false
#| message: false
#| error: false
#| eval: true
#| echo: true


dataset_tidy <- dataset_tidy %>%
  mutate(v_ex_inf = 0, chb_ha_tC = (vji_ha_m3 + v_ex_inf) * bcef_r * cf)

data.table::setDT(dataset_tidy)[, .(
  vji_sp_m3,
  vji_ha_m3,
  chb_ha_tC
  ),
  by = .(stratum_i, species_j)
] |> kbl() |> kable_styling()


## ----eq4----------------------------------------------------------------------
#| warning: false
#| message: false
#| error: false
#| eval: true
#| echo: true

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


## ----eq6----------------------------------------------------------------------
#| warning: false
#| message: false
#| error: false
#| eval: true
#| echo: true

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


## ----eq7----------------------------------------------------------------------
strata <- dataset_tidy |>
  as_tibble() |>
  distinct(stratum_i, species_j, vji_ha_m3, v_ex_inf, bcef_r, cf, chb_ha_tC, cex_ha_tC, c_rsd) |>
  mutate(v_inf = 0, f_v_inf_hwp = 1, v_notex_inf = v_inf * (1 - f_v_inf_hwp), c_nothb_inf = v_notex_inf * bcef_r * cf)

strata |> select(stratum_i, species_j, vji_ha_m3, v_ex_inf, v_notex_inf, c_nothb_inf) |> kbl(digits = 2) |> kable_styling()


## ----eq5----------------------------------------------------------------------
slash <- strata |>
  summarise(c_dwslash = sum(chb_ha_tC - cex_ha_tC + c_rsd + c_nothb_inf), .by = stratum_i)

slash |> kbl(digits = 2) |> kable_styling()


## ----eq8----------------------------------------------------------------------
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


## ----eq9----------------------------------------------------------------------
hwp <- hwp |> mutate(c_wp0 = c_ex_k * (ww + slf))

hwp |> select(stratum_i, product_k, c_ex_k, ww, slf, c_wp0) |> kbl(digits = 2) |> kable_styling()


## ----eq10---------------------------------------------------------------------
hwp <- hwp |> mutate(c_wp = c_ex_k - c_wp0)

hwp |> select(stratum_i, product_k, c_ex_k, c_wp0, c_wp) |> kbl(digits = 2) |> kable_styling()


## ----eq11---------------------------------------------------------------------
hwp <- hwp |> mutate(c_wp100 = c_wp * of)

pools <- hwp |>
  summarise(c_ex = sum(c_ex_k), c_wp0 = sum(c_wp0), c_wp = sum(c_wp), c_wp100 = sum(c_wp100), .by = stratum_i) |>
  left_join(slash, by = "stratum_i")

pools |> kbl(digits = 2) |> kable_styling()


## ----schedule-----------------------------------------------------------------
schedule <- tidyr::expand_grid(parcel_p = 1:30, stratum_i = factor(1:2)) |>
  mutate(area_ha = if_else(stratum_i == "1", 60, 40), harvest_year = parcel_p)

logged <- schedule |>
  left_join(summarise(strata, v_ex = sum(vji_ha_m3), .by = stratum_i), by = "stratum_i") |>
  summarise(volume_m3 = sum(v_ex * area_ha), area_ha = sum(area_ha), .by = harvest_year)

logged |> head(5) |> kbl(digits = 0) |> kable_styling()


## ----eq47---------------------------------------------------------------------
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


## ----eq13---------------------------------------------------------------------
# Harvester fuel use, 1.28 to 1.73 L per m3, VM0010 v1.4, Table A4, page 90
# https://verra.org/wp-content/uploads/2024/10/VM0010_IFM_LtPF_v1.4_Clean_10282024.pdf
fuel <- logged |> mutate(e_harvest = 1.28 / 1000 * ef_fuel * volume_m3)

fuel |> head(3) |> kbl(digits = 1) |> kable_styling()


## ----eq14---------------------------------------------------------------------
fuel <- fuel |> mutate(e_hauling = 1 / 1000 * ef_fuel * volume_m3)

fuel |> head(3) |> kbl(digits = 1) |> kable_styling()


## ----eq15---------------------------------------------------------------------
fuel <- fuel |> mutate(n_trucks = volume_m3 / 30)


## ----eq16---------------------------------------------------------------------
fuel <- fuel |> mutate(km_total = 50 * n_trucks * 2)


## ----eq17---------------------------------------------------------------------
fuel <- fuel |> mutate(e_transport = km_total / 2000 * ef_road)

fuel |> select(harvest_year, volume_m3, n_trucks, km_total, e_transport) |> head(3) |> kbl(digits = 1) |> kable_styling()


## ----eq18---------------------------------------------------------------------
# Sawmill electricity demand, Brazil, VM0010 v1.4, Table A5, page 91
# https://verra.org/wp-content/uploads/2024/10/VM0010_IFM_LtPF_v1.4_Clean_10282024.pdf
fuel <- fuel |> mutate(q_processing = volume_m3 * 20)


## ----eq19---------------------------------------------------------------------
fuel <- fuel |> mutate(e_processing = q_processing * 0.0005)

fuel |> select(harvest_year, q_processing, e_processing) |> head(3) |> kbl(digits = 1) |> kable_styling()


## ----eq20---------------------------------------------------------------------
generator <- fuel |> transmute(harvest_year, q_processing, pr_kw = q_processing / 2000)


## ----eq21---------------------------------------------------------------------
# Diesel generator fuel use at full load, kL per hour, VM0010 v1.4, Table A3, page 89
# https://verra.org/wp-content/uploads/2024/10/VM0010_IFM_LtPF_v1.4_Clean_10282024.pdf
table_a3 <- tibble(size_kw = c(20, 40, 60, 100, 125, 150, 200, 300, 500), fc_full = c(0.006, 0.015, 0.018, 0.028, 0.034, 0.041, 0.055, 0.081, 0.135))

generator <- generator |>
  left_join(table_a3, by = join_by(closest(pr_kw <= size_kw))) |>
  mutate(e_generator = fc_full * 2000 * ef_fuel)

generator |> head(3) |> kbl(digits = 3) |> kable_styling()


## ----eq12---------------------------------------------------------------------
fuel <- fuel |> mutate(c_fuel = e_harvest + e_hauling + e_transport + e_processing)

fuel |> select(harvest_year, e_harvest, e_hauling, e_transport, e_processing, c_fuel) |> head(3) |> kbl(digits = 1) |> kable_styling()


## ----eq22---------------------------------------------------------------------
# Aboveground net biomass growth in natural forests, 2019 Refinement, volume 4, chapter 4, Table 4.9
# https://www.ipcc-nggip.iges.or.jp/public/2019rf/index.html
rgr <- 1.3 * 0.5
years <- tibble(t = 1:30, c_rg = rgr * t)

years |> head(5) |> kbl(digits = 2) |> kable_styling()


## ----ages---------------------------------------------------------------------
ages <- schedule |>
  tidyr::expand_grid(t = 1:30) |>
  filter(harvest_year <= t) |>
  mutate(age = t - harvest_year + 1) |>
  left_join(pools, by = "stratum_i")


## ----eq23---------------------------------------------------------------------
net_1 <- ages |> filter(age == 1) |> summarise(net_1 = sum(area_ha * (c_dwslash / 10 + c_wp0 + c_wp100 / 20)), .by = t)


## ----eq24---------------------------------------------------------------------
net_2_10 <- ages |> filter(between(age, 2, 10)) |> summarise(net_2_10 = sum(area_ha * (c_dwslash / 10 + c_wp100 / 20)), .by = t)


## ----eq25---------------------------------------------------------------------
net_11_20 <- ages |> filter(between(age, 11, 20)) |> summarise(net_11_20 = sum(area_ha * c_wp100 / 20), .by = t)


## ----eq26---------------------------------------------------------------------
regrowth <- ages |>
  summarise(area_cum = sum(area_ha), .by = t) |>
  left_join(years, by = "t") |>
  mutate(net_rg = area_cum * c_rg, one_year = area_cum * rgr)

regrowth |> filter(t %in% c(1, 5, 10, 20, 30)) |> kbl(digits = 2) |> kable_styling()


## ----eq27---------------------------------------------------------------------
baseline <- net_1 |>
  left_join(net_2_10, by = "t") |>
  left_join(net_11_20, by = "t") |>
  left_join(select(regrowth, t, net_rg), by = "t") |>
  mutate(across(everything(), \(x) coalesce(x, 0)), c_net_bsl = -net_1 - net_2_10 - net_11_20 + net_rg)


## ----eq28---------------------------------------------------------------------
baseline <- baseline |> mutate(ghg_bsl = c_net_bsl * 44 / 12)

baseline |> filter(t %in% c(1:10, 20, 30)) |> kbl(digits = 0) |> kable_styling()


## ----eq29---------------------------------------------------------------------
monitoring <- dataset_tidy |>
  as_tibble() |>
  mutate(h = 25, dbh_t1 = 100 * sqrt(volume / (0.5 * h * pi / 4)), dbh_t2 = dbh_t1 + 0.5 * 5) |>
  tidyr::pivot_longer(c(dbh_t1, dbh_t2), names_to = "event", names_prefix = "dbh_", values_to = "dbh") |>
  mutate(agb_t = BIOMASS::computeAGB(D = dbh, WD = d, H = h))

plot_species <- monitoring |>
  summarise(c_ab = sum(agb_t * cf), .by = c(event, stratum_i, plot_sp, a_sp, species_j))

plot_species |> tidyr::pivot_wider(names_from = event, values_from = c_ab) |> kbl(digits = 2) |> kable_styling()


## ----eq30---------------------------------------------------------------------
plot_total <- plot_species |> summarise(c_ab = sum(c_ab), .by = c(event, stratum_i, plot_sp, a_sp))


## ----eq31---------------------------------------------------------------------
stratum_mean <- plot_total |>
  summarise(c_ab_ha = mean(c_ab / a_sp), .by = c(event, stratum_i)) |>
  tidyr::pivot_wider(names_from = event, values_from = c_ab_ha)

stratum_mean |> kbl(digits = 2) |> kable_styling()


## ----eq32---------------------------------------------------------------------
growth <- ages |>
  left_join(mutate(stratum_mean, growth_ha = (t2 - t1) / 5), by = "stratum_i") |>
  summarise(c_ab_prj = sum(area_ha * growth_ha) * 44 / 12, .by = t)

growth |> head(5) |> kbl(digits = 1) |> kable_styling()


## ----eq33---------------------------------------------------------------------
# Combustion factor, all primary tropical forests, and methane factor, tropical forest
# 2019 Refinement, volume 4, chapter 2, Tables 2.6 and 2.5
# https://www.ipcc-nggip.iges.or.jp/public/2019rf/index.html
biomass <- strata |> summarise(b_prj = sum(vji_ha_m3 * bcef_r), c_ab_bsl = sum(chb_ha_tC), .by = stratum_i)

fire <- tibble(t = 3, stratum_i = factor(1, levels = 1:2), a_burn = 10) |>
  left_join(biomass, by = "stratum_i") |>
  mutate(c_fire = a_burn * b_prj * 0.36 * 6.8 * 1e-3 * gwp[["ch4"]])

fire |> select(t, stratum_i, a_burn, b_prj, c_fire) |> kbl(digits = 1) |> kable_styling()


## ----eq35---------------------------------------------------------------------
storm <- tibble(t = 4, stratum_i = factor(2, levels = 1:2), a_dist = 5) |>
  left_join(biomass, by = "stratum_i") |>
  mutate(c_storm = a_dist * c_ab_bsl * 44 / 12)

storm |> select(t, stratum_i, a_dist, c_ab_bsl, c_storm) |> kbl(digits = 1) |> kable_styling()


## ----eq37---------------------------------------------------------------------
il <- strata |>
  summarise(inf_ratio = sum(v_ex_inf) / sum(vji_ha_m3), .by = stratum_i) |>
  mutate(a_il = c(20, 0), ap = a_il * 0.03, c_il_plots = c(2, 0), c_il = if_else(ap > 0, a_il * c_il_plots / ap, 0))

c_ex_logged <- pools |> left_join(filter(schedule, parcel_p == 1), by = "stratum_i") |> summarise(sum(c_ex * 44 / 12 * area_ha)) |> pull()

c_illegal <- (sum(il$c_il * (1 + il$inf_ratio)) + fuel$c_fuel[1] * sum(il$c_il) / c_ex_logged) / 5
c_illegal


## ----eq38---------------------------------------------------------------------
project <- growth |>
  left_join(select(fire, t, c_fire), by = "t") |>
  left_join(select(storm, t, c_storm), by = "t") |>
  mutate(across(c(c_fire, c_storm), \(x) coalesce(x, 0)), c_illegal = c_illegal, c_net_prj = c_ab_prj - (c_fire + c_storm + c_illegal))


## ----eq39---------------------------------------------------------------------
project <- project |> mutate(c_net_prj_total = cumsum(c_net_prj))

project |> head(10) |> kbl(digits = 1) |> kable_styling()


## ----leakage------------------------------------------------------------------
leakage <- tibble(stratum_i = factor(1:2), area_ha = c(1800, 1200), pmp = c(0.50, 0.65), pml_ft = 0.50) |>
  mutate(difference = pml_ft / pmp - 1, lf_me = case_when(difference < -0.15 ~ 0.7, difference > 0.15 ~ 0.2, .default = 0.4))

lf_me <- weighted.mean(leakage$lf_me, leakage$area_ha)

leakage |> kbl(digits = 2) |> kable_styling()


## ----eq42---------------------------------------------------------------------
u_total <- sqrt(0.12^2 + 0.10^2)
u_deduction <- if_else(u_total > 0.15, u_total, 0)

c(lf_me = lf_me, u_total = u_total, u_deduction = u_deduction) |> round(3)


## ----eq40---------------------------------------------------------------------
credits <- baseline |>
  select(t, ghg_bsl) |>
  left_join(select(project, t, c_net_prj), by = "t") |>
  left_join(select(fuel, t = harvest_year, c_fuel), by = "t") |>
  mutate(er = (c_fuel - pmin(0, ghg_bsl) + pmin(0, c_net_prj)) * (1 - lf_me) * (1 - u_deduction))


## ----eq41---------------------------------------------------------------------
credits <- credits |> mutate(cr = (pmax(0, c_net_prj) - pmax(0, ghg_bsl)) * (1 - u_deduction))

credits |> filter(t %in% c(1:10, 20, 30)) |> kbl(digits = 0) |> kable_styling()


## ----eq43---------------------------------------------------------------------
credits <- credits |> mutate(bu_cr = (pmax(0, c_net_prj) - pmax(0, ghg_bsl)) * 0.15)


## ----eq44---------------------------------------------------------------------
credits <- credits |> mutate(bu_er = (pmin(0, c_net_prj) - pmin(0, ghg_bsl)) * 0.15)


## ----eq45---------------------------------------------------------------------
credits <- credits |> mutate(vcu_cr = cr - bu_cr)


## ----eq46---------------------------------------------------------------------
credits <- credits |> mutate(vcu_er = er - bu_er)

credits |> filter(t %in% c(1:10, 20, 30)) |> select(t, er, bu_er, vcu_er, cr, bu_cr, vcu_cr) |> kbl(digits = 0) |> kable_styling()


## -----------------------------------------------------------------------------
#| eval: false
# htmltools::includeHTML("dataMaid_dataset_tidy.html")


## -----------------------------------------------------------------------------
# convert markdown to script.R 
xfun::Rscript_call(knitr::purl, list("index.qmd", output = "VM0010.R", quiet = TRUE))

# display environment setup
devtools::session_info()

