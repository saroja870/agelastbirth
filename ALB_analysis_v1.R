## ============================================================================
## ALB PROJECT — 01. DATA PREPARATION  (with valid-range cleaning)
## Produces ONE analysis-ready woman-level file for the entry/quantum/pace
## decomposition of age at last birth (ALB) and children ever born (CEB).
##
## INPUT : Data/br_women_intervals_march2026.rds   (from 00b or dhs_br_intervals.R)
## OUTPUT: Data/alb_analysis_ready.rds
## ============================================================================

rm(list = ls()); Sys.setenv(LANGUAGE = "en")
suppressPackageStartupMessages({
  library(tidyverse); library(data.table); library(rdhs); library(haven)
})

if (FALSE){

## ---- 0. Read interval-enriched woman file ---------------------------------
w <- readRDS("../Data/br_women_intervals_march2026.rds"); setDT(w)
stopifnot(all(c("afb","alb","ibi_mean","ibi_last","sh_long") %in% names(w)))

## ---- 1. Region label (DHS metadata) ---------------------------------------
w[, DHS_CountryCode := country]
region <- dhs_surveys(returnFields = c("CountryName","RegionName","DHS_CountryCode")) |>
  unique() |> as.data.table()
w <- region[w, on = "DHS_CountryCode"]
w[, country := CountryName]

## ---- 2. Fixed interview YEAR (CMC -> AD, with calendar fixes) --------------
cmc_year <- function(cmc) ifelse(is.na(cmc), NA_integer_, 1900L + (cmc - 1L) %/% 12L)
w[, int_year := cmc_year(v008)]

w[, `:=`(y_min = min(int_year, na.rm = TRUE),
         y_max = max(int_year, na.rm = TRUE),
         nyr   = uniqueN(int_year)), by = .(country, file)]
w[nyr <= 2 & (y_max - y_min) == 1, int_year := y_min]
w[, c("y_min","y_max","nyr") := NULL]

w[country == "Nepal" & int_year > 2050, int_year := int_year - 56L]
w[country == "Nepal" & int_year == 1952, int_year := 1996L]
w[country == "Afghanistan", int_year := 2015L]

## ---- 3. Ages, span, birth cohort ------------------------------------------
w[, span := alb - afb]
w[, coh_start := floor((int_year - v012) / 5) * 5]
w[, cohort := paste0(coh_start, "-", coh_start + 4L)]

## ---- 4. Education & parity -------------------------------------------------
with(w,table(v106))

w <- w[v106 < 4]
w[, edu := fcase(v106 == 0, "No education",
                 v106 == 1, "Primary",
                 v106 %in% 2:3, "Secondary & above")]
w[, edu := factor(edu, levels = c("No education","Primary","Secondary & above"))]
w[, parity := factor(fifelse(v201 > 3, "4+", as.character(v201)),
                     levels = c("1","2","3","4+"))]




with(w,table(edu))

## ---- 5. Completed-fertility flag (optional robustness cut) -----------------
w[, completed_fert := (v623 == 5) | (v226 == 994) | (v215 == 994) |
    (v602 %in% c(3, 5)) | (v376 %in% c(23, 24))]

## ---- 6. VALID-RANGE CLEANING ----------------------------------------------
## Remove demographically impossible values (CMC/date errors, heaping artefacts)
## that appeared in the raw summary: afb<12, alb>60, absurd intervals.
n0 <- nrow(w)

w[, afb_ok := is.finite(afb) & afb >= 12 & afb <= 49]
w[, alb_ok := is.finite(alb) & alb >= 12 & alb <= 60 & alb >= afb]
# intervals: keep only biologically plausible spacing; cap the long tail.
# (>= 7 months minimum between live births; <= 180 months / 15y as upper bound)
w[, ibi_ok := is.na(ibi_mean) | (ibi_mean >= 7 )]
w[!is.na(ibi_last), ibi_last := NA_real_]   # drop terminal outliers

w <- w[afb_ok & alb_ok & ibi_ok]
cat("cleaning removed", n0 - nrow(w), "of", n0, "women (",
    round(100*(n0-nrow(w))/n0, 1), "% )\n")


## drop India subnational state files (keep national IA only)
india_states <- c("AP","AR","AS","BH","DL","GJ","GO","HP","HR","JM",
                  "KA","MG","MH","MN","MP","OR","PJ","RJ","SK","UP","WB")
w <- w[!(DHS_CountryCode %in% india_states)]

## rescue Namibia (code "NA" was read as missing region)
w[DHS_CountryCode == "NA", `:=`(country = "Namibia",
                                RegionName = "Sub-Saharan Africa")]



#%  giving birth after 40 by year and region-----------------------------

w[v012 %in% 48:49 & v201 >= 1, .(
  n = .N,
  p_alb_ge40 = round(100 * weighted.mean(alb >= 40, wt), 1),
  p_alb_ge45 = round(100 * weighted.mean(alb >= 45, wt), 1)),
  by = .(RegionName, cohort)][order(RegionName, cohort)]


# share of women whose last birth was at 40+, by cohort and region
# (women seen at 48-49, so nearly done having children)

late <- w[v012 %in% 48:49 & v201 >= 1,
          .(pct40 = 100 * weighted.mean(alb >= 45, wt),
            n = .N),
          by = .(RegionName, coh_start)]

late <- late[n >= 200]   # drop tiny, noisy cells

ggplot(late, aes(coh_start, pct40, colour = RegionName)) +
  geom_line(linewidth = 1) +
  geom_point() +
  labs(x = "Birth cohort", y = "% with last birth at 45+",
       colour = NULL,
       title = "The end of childbearing is moving earlier") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")



w <- w[v012 >= 15 & v012 <= 49]

# w[v012 %in% 45:49 & v201 >= 1,
#   .N, by = .(country, cohort, edu)][N >= 30][order(country, cohort, edu)]
# 
# w[v012 %in% 45:49 & v201 >= 1,
#   .(n_cohorts = uniqueN(cohort), n_women = .N),
#   by = country][order(n_cohorts)]

## ALB PROJECT — DIAGNOSTICS ON w  (run BEFORE building ana)-------------
## w = interval-enriched woman file, after date/edu/cohort prep but before the
## 40+ / column-trim restriction. Purpose: see what the sample cut will do and
## catch data problems while everything is still visible.

## ---- check. age-window counts: how many survive each cutoff --------------------
cat("\n== women by age-at-interview cutoff ==\n")
print(w[, .(
  all        = .N,
  age40plus  = sum(v012 >= 40),
  age45plus  = sum(v012 >= 45),
  age50plus  = sum(v012 >= 50))])

##  cohort coverage: which cohorts are thin / empty per region ---------
cat("\n== n by region x cohort (watch the youngest & oldest) ==\n")
print(dcast(w[v012 >= 40], RegionName ~ cohort, value.var = "uid",
            fun.aggregate = length))

##  education distribution by region (are cells fillable?) -------------
cat("\n== education share by region (women 40+) ==\n")
print(dcast(w[v012 >= 40], RegionName ~ edu, value.var = "uid",
            fun.aggregate = length))





##  parity distribution (parity-1 women have no intervals) -------------
cat("\n== parity distribution, women 40+ ==\n")
print(w[v012 >= 40, .N, by = parity][order(parity)])


## ---- 7. Primary analysis sample -------------------------------------------

ana <- w[v012 >= 40 & v201 >= 1 & !is.na(int_year) & !is.na(country) & !is.na(edu)]
ana[, residence := factor(v025, levels = c(1, 2), labels = c("urban", "rural"))]
ana <- ana[, .(
  uid, country, RegionName, int_year, cohort, coh_start, v012,
  edu, parity, v201, completed_fert,
  afb, alb, span,residence,
  n_births_valid, ibi_mean, ibi_median, ibi_first, ibi_last,
  sh_short, sh_medium, sh_long,
  wt, cluster, strata
)]

## ---- 8. Save + sanity by region -------------------------------------------
# saveRDS(ana, "../Data/alb_analysis_ready.rds")

# cat("\nfinal sample:", nrow(ana),
#     "| countries:", uniqueN(ana$country), "\n\n")
# print(ana[, .(n = .N,
#               afb  = round(weighted.mean(afb,  wt), 1),
#               alb  = round(weighted.mean(alb,  wt), 1),
#               span = round(weighted.mean(span, wt), 1),
#               ibi_mean = round(weighted.mean(ibi_mean, wt, na.rm = TRUE), 1),
#               ibi_last = round(weighted.mean(ibi_last, wt, na.rm = TRUE), 1)),
#           by = RegionName][order(-alb)])

}


##read data
ana<-read_rds("Data/alb_analysis_ready.rds")

# start from the 45-49 women (near-complete childbearing)
d <- ana[v012 %in% 45:49 & v201 >= 1 & !is.na(afb) & !is.na(alb)]


# build the regions by listing which countries go where
# (edit these lists to match exactly the country names in your data)
central_africa  <- c("Cameroon","Chad","Congo","Congo Democratic Republic",
                     "Gabon","Angola")
east_africa     <- c("Burundi","Ethiopia","Kenya","Madagascar","Malawi",
                     "Mozambique","Rwanda","Tanzania","Uganda","Zambia",
                     "Zimbabwe","Comoros")
southern_africa <- c("Eswatini","Lesotho","Namibia","South Africa")
west_africa     <- c("Nigeria","Ghana","Senegal","Mali","Niger","Burkina Faso",
                     "Benin","Guinea","Sierra Leone","Liberia","Togo","Gambia",
                     "Mauritania","Cote d'Ivoire","Central African Republic",
                     "Sao Tome and Principe")
south_sea_asia  <- c("Afghanistan","Bangladesh","Cambodia","India","Indonesia",
                     "Maldives","Myanmar","Nepal","Pakistan","Philippines",
                     "Sri Lanka","Thailand","Timor-Leste","Vietnam")
lac             <- c("Bolivia","Brazil","Colombia","Dominican Republic",
                     "Guatemala","Haiti","Honduras","Mexico","Nicaragua",
                     "Paraguay","Peru","Ecuador","El Salvador","Guyana",
                     "Trinidad and Tobago")

# assign each woman to a region; anyone not listed becomes NA and is dropped
d[, region := fcase(
  country %in% central_africa,  "Central Africa",
  country %in% east_africa,     "East Africa",
  country %in% southern_africa, "Southern Africa",
  country %in% west_africa,     "West Africa",
  country %in% south_sea_asia,  "South & Southeast Asia",
  country %in% lac,             "Latin America & Caribbean"
)]

## ============================================================
## ALB BY EDUCATION — regional analysis (POOLED across countries)
## Women aged 45-49, near-complete childbearing.
## Regional estimates POOL all women (DHS weights within country),
## so larger samples contribute more. Reported at regional level.
## ============================================================

## ---- 0. Region setup (already built earlier: object `d`) --------------------
## `d` = ana[45-49, has a child], with `region` assigned and edu/cohort ready.

## quick sanity: women & countries per region
d[, .(n = .N, countries = uniqueN(country)), by = region][order(region)]

d<-d[!is.na(region)]
## for the education analysis, drop pre-1945 cohorts (secondary+ too thin there)
de <- d[coh_start >= 1945]
de[, coh_start := ifelse(coh_start >= 1970, 1970, coh_start)] # merged last two cohorts as there are not survey in all countries after 2020

## ============================================================
## STEP 1 — Trend in age at first and last birth across cohorts
## Thin grey = individual countries; thick = POOLED regional average
## (uses all cohorts, since no education split here)
## ============================================================

# per-country means (thin grey lines)
by_country <- d[, .(
  AFB = weighted.mean(afb, wt),
  ALB = weighted.mean(alb, wt),
  n   = .N
), by = .(region, country, coh_start)]
by_country <- by_country[n >= 50]                 # drop tiny country cells

# POOLED regional means (thick lines): all women together, weighted by wt
by_region <- d[, .(
  AFB = weighted.mean(afb, wt),
  ALB = weighted.mean(alb, wt)
), by = .(region, coh_start)]

# stack first/last birth into one column for both
cl <- melt(by_country, id.vars = c("region","country","coh_start"),
           measure.vars = c("AFB","ALB"),
           variable.name = "measure", value.name = "age")
rl <- melt(by_region, id.vars = c("region","coh_start"),
           measure.vars = c("AFB","ALB"),
           variable.name = "measure", value.name = "age")

ggplot() +
  geom_line(data = cl,
            aes(coh_start, age, group = interaction(country, measure)),
            colour = "grey75", linewidth = 0.3) +
  geom_line(data = rl,
            aes(coh_start, age, colour = measure),
            linewidth = 1.3) +
  facet_wrap(~ region) +
  labs(x = "Birth cohort of women", y = "Age (years)", colour = NULL,
       title = "Age at first and last birth across cohorts",
       subtitle = "Thin grey = individual countries; thick = pooled regional average") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")


## ============================================================
## STEP 2 — Age at last birth by EDUCATION, across cohorts & regions
## POOLED: all women in region-edu-cohort together
## ============================================================

alb_region_edu <- de[!is.na(edu), .(
  ALB = weighted.mean(alb, wt),
  n   = .N
), by = .(region, coh_start, edu)]
alb_region_edu <- alb_region_edu[n >= 100]        # keep sizeable cells only

ggplot(alb_region_edu, aes(coh_start, ALB, colour = edu, shape = edu)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  facet_wrap(~ region) +
  labs(x = "Birth cohort of women", y = "Mean age at last birth",
       colour = "Education", shape = "Education",
       title = "Age at last birth by education, across cohorts and regions") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")



afb_region_edu <- de[!is.na(edu), .(
  AFB = weighted.mean(afb, wt),
  n   = .N
), by = .(region, coh_start, edu)]
afb_region_edu <- afb_region_edu[n >= 100]        # keep sizeable cells only

ggplot(afb_region_edu, aes(coh_start, AFB, colour = edu, shape = edu)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  facet_wrap(~ region) +
  labs(x = "Birth cohort of women", y = "Mean age at first birth",
       colour = "Education", shape = "Education",
       title = "Age at first birth by education, across cohorts and regions") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")
## ============================================================
## STEP 3 — DECOMPOSITION of ALB change, by education
## Each education group treated as its own population.
## POOLED within region-edu-cohort. Change split into:
##   entry   = later/earlier first birth
##   quantum = fewer/more children
##   pace    = wider/tighter spacing
## ============================================================

# ingredients per region x education x cohort (POOLED)
agg_e <- de[!is.na(edu), .(
  n     = .N,
  mAFB  = weighted.mean(afb, wt),
  mALB  = weighted.mean(alb, wt),
  mspan = weighted.mean(alb - afb, wt),
  N     = weighted.mean(v201 - 1, wt)             # mean number of birth-gaps
), by = .(region, edu, coh_start)]
agg_e[, Ibar := mspan / N]                        # mean gap length
setorder(agg_e, region, edu, coh_start)

# line up previous cohort within each region-education group
agg_e[, `:=`(
  ALB_prev = shift(mALB), AFB_prev = shift(mAFB),
  N_prev   = shift(N),    I_prev   = shift(Ibar),
  n_prev   = shift(n)
), by = .(region, edu)]

# decompose cohort-to-cohort change (both cohorts must be sizeable)
dec_e <- agg_e[!is.na(ALB_prev) & pmin(n, n_prev) >= 100]
dec_e[, dALB    := mALB - ALB_prev]
dec_e[, entry   := mAFB - AFB_prev]
dec_e[, quantum := (N - N_prev)    * (Ibar + I_prev) / 2]
dec_e[, pace    := (Ibar - I_prev) * (N + N_prev)   / 2]
dec_e[, check   := round(entry + quantum + pace - dALB, 4)]   # must be ~0

# --- 3a. Full decomposition: all cohort steps (region x education grid) ---
dec_long <- melt(dec_e,
                 id.vars = c("region","edu","coh_start","dALB"),
                 measure.vars = c("entry","quantum","pace"),
                 variable.name = "component", value.name = "years")

ggplot(dec_long, aes(coh_start, years, fill = component)) +
  geom_col() +
  geom_point(aes(y = dALB), colour = "black", size = 1.5) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  facet_grid(region ~ edu) +
  scale_fill_manual(values = c(entry = "#0072B2", quantum = "#D55E00", pace = "#009E73")) +
  labs(x = "Birth cohort of women",
       y = "Contribution to change in mean ALB (years)", fill = NULL,
       title = "What drives the change in age at last birth, by education?",
       subtitle = "Bars = components; black dot = total change per cohort step") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")


## STEP 4 — First vs last cohort: total change decomposed---------------------------------------------
## Cleaner summary: one comparison per region x education


# earliest and latest cohort's values, per region x education
ends <- agg_e[!is.na(edu), .SD[c(1, .N)], by = .(region, edu),
              .SDcols = c("coh_start","mAFB","mALB","N","Ibar","n")]
ends[, which := c("first","last"), by = .(region, edu)]

# first and last side by side
w <- dcast(ends, region + edu ~ which,
           value.var = c("mAFB","mALB","N","Ibar","coh_start","n"))
# w <- w[pmin(n_first, n_last) >= 100]              # both ends sizeable

# decompose total change first -> last
w[, dALB    := mALB_last - mALB_first]
w[, entry   := mAFB_last - mAFB_first]
w[, quantum := (N_last - N_first)       * (Ibar_last + Ibar_first) / 2]
w[, pace    := (Ibar_last - Ibar_first) * (N_last + N_first)       / 2]

# order regions by transition stage
all_regions <- c("West Africa","Central Africa","East Africa","Southern Africa",
                 "Latin America & Caribbean","South & Southeast Asia")
w[, region := factor(region, levels = all_regions)]

w_long <- melt(w, id.vars = c("region","edu","dALB"),
               measure.vars = c("entry","quantum","pace"),
               variable.name = "component", value.name = "years")

ggplot(w_long, aes(edu, years, fill = component)) +
  geom_col() +
  geom_point(aes(y = dALB), colour = "black", size = 2) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  facet_wrap(~ region) +
  scale_fill_manual(values = c(entry = "#0072B2", quantum = "#D55E00", pace = "#009E73")) +
  labs(x = "Education", y = "Total change in mean ALB, first to last cohort (years)",
       fill = NULL,
       title = "What drove the total change in age at last birth?",
       subtitle = "Earliest vs latest cohort; bars = components, black dot = net change") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 20, hjust = 1))



# Southern Africa sample sizes by education and cohort
de[region == "Southern Africa", .N, by = .(edu, coh_start)][order(edu, coh_start)]
# the exact first & last cohort cells used in the first-vs-last decomposition
w[region == "Southern Africa", .(edu, coh_start_first, n_first, coh_start_last, n_last)]


#Country level decomposition  (10 years group cohort))---------------------------------
# build 10-year cohort groups on the education-safe data
dc <- de[!is.na(edu)]

# group birth cohorts into 10-year bands
dc[, coh10 := fcase(
  coh_start %in% 1945:1954, "1945-54",
  coh_start %in% 1955:1964, "1955-64",
  coh_start >= 1965,        "1965+"
)]
dc[, coh10 := factor(coh10, levels = c("1945-54","1955-64","1965+"))]

# how many women per country x education x 10-year cohort (to see how thin it gets)
# chk <- dc[, .N, by = .(country, edu, coh10)]
# chk[, .(min_cell = min(N), median_cell = as.integer(median(N)),
#         n_small = sum(N < 50)), by = country][order(min_cell)]

library(patchwork)   # for stacking panels; install.packages("patchwork") if needed

comp_cols <- c(entry = "#0072B2", quantum = "#D55E00", pace = "#009E73")
edu_cols  <- c("no education" = "#D55E00", "primary" = "#009E73",
               "secondary & above" = "#0072B2")

# --- ingredients per country x edu x 10-year cohort ---
agg_c <- dc[, .(
  n     = .N,
  mAFB  = weighted.mean(afb, wt),
  mALB  = weighted.mean(alb, wt),
  mspan = weighted.mean(alb - afb, wt),
  N     = weighted.mean(v201 - 1, wt)
), by = .(country, edu, coh10)]
agg_c[, Ibar := mspan / N]
agg_c <- agg_c[n >= 50]                       # drop the few thin cells
setorder(agg_c, country, edu, coh10)

# only keep countries that have at least 2 cohort groups (need first vs last)
ok <- agg_c[, uniqueN(coh10), by = country][V1 >= 2, country]
agg_c <- agg_c[country %in% ok]

# --- write one page per country ---
pdf("Graph/ALB_by_country.pdf", width = 8, height = 10)

for (cc in sort(unique(agg_c$country))) {
  ac <- agg_c[country == cc]
  
  ## Panel A: decomposition first vs last cohort, per education
  # take first and last available cohort within each education group
  ends <- ac[, .SD[c(1, .N)], by = edu]
  ends[, which := c("first","last"), by = edu]
  wdec <- dcast(ends, edu ~ which,
                value.var = c("mAFB","mALB","N","Ibar"))
  wdec <- wdec[!is.na(mALB_first) & !is.na(mALB_last)]
  
  wdec[, dALB    := mALB_last - mALB_first]
  wdec[, entry   := mAFB_last - mAFB_first]
  wdec[, quantum := (N_last - N_first)       * (Ibar_last + Ibar_first) / 2]
  wdec[, pace    := (Ibar_last - Ibar_first) * (N_last + N_first)       / 2]
  
  dlong <- melt(wdec, id.vars = c("edu","dALB"),
                measure.vars = c("entry","quantum","pace"),
                variable.name = "component", value.name = "years")
  
  pA <- ggplot(dlong, aes(edu, years, fill = component)) +
    geom_col() +
    geom_point(aes(y = dALB), colour = "black", size = 2) +
    geom_hline(yintercept = 0, linewidth = 0.3) +
    scale_fill_manual(values = comp_cols) +
    labs(x = NULL, y = "Change in ALB (yrs)", fill = NULL,
         subtitle = "Decomposition: first vs last cohort (dot = net change)") +
    theme_minimal(base_size = 10) +
    theme(legend.position = "bottom",
          axis.text.x = element_text(angle = 15, hjust = 1))
  
  ## Panel B: AFB by education across cohorts
  pB <- ggplot(ac, aes(coh10, mAFB, colour = edu, group = edu)) +
    geom_line(linewidth = 0.9) + geom_point(size = 2) +
    scale_colour_manual(values = edu_cols) +
    labs(x = NULL, y = "Mean AFB", colour = NULL,
         subtitle = "Age at first birth by education") +
    theme_minimal(base_size = 10) + theme(legend.position = "none")
  
  ## Panel C: ALB by education across cohorts
  pC <- ggplot(ac, aes(coh10, mALB, colour = edu, group = edu)) +
    geom_line(linewidth = 0.9) + geom_point(size = 2) +
    scale_colour_manual(values = edu_cols) +
    labs(x = "Birth cohort group", y = "Mean ALB", colour = NULL,
         subtitle = "Age at last birth by education") +
    theme_minimal(base_size = 10) + theme(legend.position = "bottom")
  
  # stack the three panels, title = country name
  print(
    (pA / pB / pC) +
      plot_annotation(title = cc,
                      theme = theme(plot.title = element_text(face = "bold", size = 13)))
  )
}

dev.off()
