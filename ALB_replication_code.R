# =====================================================================================
# When does childbearing end? Fertility transition and educational differences in
# age at last birth
# Saroja Adhikari and D. Susie Lee
#
# Replication code: data preparation, analysis, Figures 1-5 and Appendix figures 1-4.
#
# Input : ../Data/alb_analysis_ready.rds
#         One row per woman, built from DHS birth histories. Variables used:
#           uid       woman identifier; the survey file name is the part before "_"
#           country   country name
#           coh_start first year of the woman's five-year birth cohort
#           v012      age at interview
#           v201      number of children ever born
#           wt        DHS sampling weight
#           edu       education: "No education", "Primary", "Secondary & above"
#           afb, alb  age at first and at last (most recent) live birth
#           span      reproductive span: alb - afb
#           int_year  year of interview
# Output: ../Figures/final/  (one PNG per figure, 16 cm wide to fit a page)
#
# Run the whole file from top to bottom. Each section uses objects made before it.
# =====================================================================================

rm(list = ls())

# 0. PACKAGES, PATHS AND SETTINGS ----------------------------------------------------

library(tidyverse)
library(patchwork)
library(ggrepel)

data_file <- "../Data/alb_analysis_ready.rds"
fig_dir   <- "../Figures/final"
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

# Weighted mean that ignores missing values.
wmean <- function(x, w) weighted.mean(x, w, na.rm = TRUE)

MIN_CELL   <- 30    # minimum number of women in a country x cohort x education group
PARITY_TOP <- 10    # completed parity 10 means "10 or more births"

# Cohorts compared in the decompositions (Figures 3-5).
COHORT_EARLY <- 1955   # 1955-1959
COHORT_LATE  <- 1970   # 1970-1974

# Width of all figures in cm (full text width of a page).
FIG_WIDTH <- 16


# Regions and countries --------------------------------------------------------------

west_africa     <- c("Benin", "Burkina Faso", "Cote d'Ivoire", "Gambia", "Ghana", "Guinea", "Liberia",
                     "Mali", "Niger", "Nigeria", "Senegal", "Sierra Leone", "Togo")
central_africa  <- c("Cameroon", "Central African Republic", "Chad", "Congo", "Congo Democratic Republic",
                     "Gabon", "Sao Tome and Principe")
east_africa     <- c("Burundi", "Comoros", "Ethiopia", "Kenya", "Madagascar", "Malawi", "Mozambique",
                     "Rwanda", "Tanzania", "Uganda", "Zambia", "Zimbabwe")
southern_africa <- c("Eswatini", "Lesotho", "Namibia", "South Africa")
lac             <- c("Bolivia", "Brazil", "Colombia", "Dominican Republic", "Guatemala", "Guyana", "Haiti",
                     "Honduras", "Nicaragua", "Paraguay", "Peru")
asia            <- c("Afghanistan", "Bangladesh", "Cambodia", "India", "Indonesia", "Maldives", "Myanmar",
                     "Nepal", "Pakistan", "Philippines", "Timor-Leste", "Vietnam")

region_order <- c("West Africa", "Central Africa", "East Africa", "Southern Africa",
                  "Latin America & Caribbean", "South & Southeast Asia")

# The 24 countries with enough women in every education group in the 1955-1959 and
# 1970-1974 cohorts (used in Figure 1, Figures 3-5 and the appendix).
study_countries <- c("Liberia", "Ghana", "Mali", "Benin", "Senegal", "Nigeria",
                     "DR Congo", "Cameroon",
                     "Rwanda", "Kenya", "Uganda", "Madagascar", "Zambia", "Malawi", "Tanzania",
                     "Colombia", "Haiti",
                     "Nepal", "Cambodia", "Pakistan", "India", "Bangladesh", "Philippines", "Indonesia")

cohort_order <- c("1935-1944", "1945-1949", "1950-1954", "1955-1959",
                  "1960-1964", "1965-1969", "1970-1974", "1975-1979")

edu_levels <- c("No education", "Primary", "Secondary & above")


# Colours used in all figures ---------------------------------------------------------

edu_cols  <- c("No education" = "red3", "Primary" = "#E69F00", "Secondary & above" = "#0072B2")
comp_cols <- c("Entry" = "#01857A", "Quantum" = "#8C510A", "Spacing" = "#E6C88A")


# Common look of all figures ---------------------------------------------------------

theme_alb <- theme_minimal(base_size = 10) +
  theme(axis.text        = element_text(colour = "black"),
        axis.title       = element_text(colour = "black"),
        legend.text      = element_text(colour = "black"),
        strip.text       = element_text(face = "bold", colour = "black"),
        strip.background = element_rect(fill = "grey95", colour = NA),
        panel.grid.minor = element_blank(),
        legend.position  = "bottom")


# 1. READ AND PREPARE DATA ---------------------------------------------------------------

ana <- read_rds(data_file) |> as_tibble()

d <- ana |>
  mutate(survey = str_extract(uid, "^[^_]+"),
         region6 = case_when(country %in% west_africa     ~ "West Africa",
                             country %in% central_africa  ~ "Central Africa",
                             country %in% east_africa     ~ "East Africa",
                             country %in% southern_africa ~ "Southern Africa",
                             country %in% lac             ~ "Latin America & Caribbean",
                             country %in% asia            ~ "South & Southeast Asia",
                             TRUE ~ NA_character_),
         # Women born before 1940 are grouped into one cohort (1935-1944).
         coh_start = if_else(coh_start < 1940, 1940, floor(coh_start / 5) * 5),
         cohort = if_else(coh_start == 1940, "1935-1944", paste0(coh_start, "-", coh_start + 4)),
         parity_d = pmin(as.integer(v201), PARITY_TOP),
         edu = factor(edu, levels = edu_levels)) |>
  # Women aged 45-49 with at least one live birth and valid birth timing.
  filter(!is.na(region6), coh_start %in% seq(1940, 1975, 5),
         v012 %in% 45:49, v201 >= 1, wt > 0,
         !is.na(afb), !is.na(alb), !is.na(span), span >= 0) |>
  mutate(country = recode(country, "Congo Democratic Republic" = "DR Congo"))

# Survey weights.
# Several surveys can cover the same country and cohort. We divide each woman's DHS
# weight by the mean weight of all women in the same survey, country and cohort.
# The weights of a survey then sum to its number of women, so surveys are pooled in
# proportion to their sample size. DHS weights are kept within each survey.
d <- d |>
  group_by(survey, country, cohort) |>
  mutate(w = wt / mean(wt)) |>
  ungroup()


# 2. SAMPLE ---------------------------------------------------------------------------------

# Whole sample (regional trends, Figure 2).
d |> summarise(women = n(), surveys = n_distinct(survey), countries = n_distinct(country))

# 24 study countries, all cohorts (Figure 1 and Appendix 1-2).
d |> filter(country %in% study_countries) |> summarise(women = n())

# 24 study countries, 1955-1959 and 1970-1974 cohorts (Figures 3-5).
d |> filter(country %in% study_countries, coh_start %in% c(COHORT_EARLY, COHORT_LATE)) |>
  count(cohort)

# Table 1: women, surveys and survey years by country.
table1 <- d |>
  group_by(region6, country) |>
  summarise(women = n(), surveys = n_distinct(survey),
            first_year = min(int_year), last_year = max(int_year), .groups = "drop") |>
  arrange(factor(region6, levels = region_order), country)
print(table1, n = Inf)


# 3. ESTIMATES BY COUNTRY, COHORT AND EDUCATION -----------------------------------------

# Mean age at first birth (MAFB), mean age at last birth (MALB), mean reproductive span
# and mean parity for each country x cohort x education group. Groups with fewer than
# MIN_CELL women are dropped.
cell <- d |>
  group_by(country, region6, coh_start, cohort, edu) |>
  summarise(n = n(), afb = wmean(afb, w), alb = wmean(alb, w),
            span = wmean(span, w), mean_parity = wmean(v201, w), .groups = "drop") |>
  filter(n >= MIN_CELL)

# Same measures for all women in a country and cohort (education groups combined).
cell_total <- d |>
  group_by(country, region6, coh_start, cohort) |>
  summarise(n = n(), afb = wmean(afb, w), alb = wmean(alb, w), .groups = "drop") |>
  filter(n >= MIN_CELL)


# Country order used in Figures 3, 4 and Appendix 3 --------------------------------------
# Countries are grouped by region. Within each region they are ordered by the average
# change in MALB across education groups between the two cohorts.

malb_change <- cell |>
  filter(country %in% study_countries, coh_start %in% c(COHORT_EARLY, COHORT_LATE)) |>
  select(country, region6, coh_start, edu, alb) |>
  pivot_wider(names_from = coh_start, values_from = alb, names_prefix = "alb_") |>
  mutate(change = .data[[paste0("alb_", COHORT_LATE)]] - .data[[paste0("alb_", COHORT_EARLY)]])

country_order <- malb_change |>
  group_by(region6, country) |>
  summarise(change = mean(change), .groups = "drop") |>
  arrange(factor(region6, levels = region_order), change)

# Make the y axis: a bold row with the region name, followed by its countries.
make_axis <- function(ord, indent = "   ") {
  lv <- c()
  for (r in unique(ord$region6)) {
    lv <- c(lv, paste0("HDR_", r), ord$country[ord$region6 == r])
  }
  lv  <- rev(lv)                       # first region at the top
  hdr <- startsWith(lv, "HDR_")
  list(levels = lv,
       labels = ifelse(hdr, sub("^HDR_", "", lv), paste0(indent, lv)),
       face   = ifelse(hdr, "bold", "plain"))
}

ax <- make_axis(country_order)


# 4. FIGURE 1: DISTRIBUTION OF AGE AT LAST BIRTH BY COHORT AND COUNTRY ------------------

# Percentage of women by (completed) age at last birth within each country and cohort.
alb_dist <- d |>
  filter(country %in% study_countries) |>
  mutate(alb_age = floor(alb)) |>
  group_by(country, region6, cohort, alb_age) |>
  summarise(weight = sum(w), .groups = "drop") |>
  group_by(country, region6, cohort) |>
  mutate(percent = weight / sum(weight) * 100) |>
  ungroup()

# Five-age centred moving average to smooth age-specific fluctuations.
alb_dist <- alb_dist |>
  group_by(country, region6, cohort) |>
  complete(alb_age = 15:49, fill = list(weight = 0, percent = 0)) |>
  arrange(alb_age, .by_group = TRUE) |>
  mutate(percent_smooth = (lag(percent, 2, default = 0) + lag(percent, 1, default = 0) + percent +
                             lead(percent, 1, default = 0) + lead(percent, 2, default = 0)) / 5) |>
  ungroup() |>
  mutate(country = factor(country, levels = study_countries),
         cohort  = factor(cohort, levels = cohort_order))

fig1 <- ggplot(alb_dist, aes(alb_age, percent_smooth, colour = cohort, group = cohort)) +
  geom_line(linewidth = .6) +
  facet_wrap(~ country, ncol = 4, scales = "free_y") +
  scale_colour_viridis_d(option = "turbo", direction = -1, end = .9, name = "Birth cohort") +
  scale_x_continuous(breaks = seq(15, 45, 5), limits = c(15, 49)) +
  labs(x = "Age at last birth", y = "Percentage of sampled women") +
  theme_alb +
  theme(panel.grid.major.x = element_blank(),
        axis.text = element_text(size = 7.5),
        strip.text = element_text(size = 8.5),
        legend.key.width = unit(.8, "cm")) +
  guides(colour = guide_legend(nrow = 2))

ggsave(file.path(fig_dir, "Figure1_ALB_distribution.png"), fig1,
       width = FIG_WIDTH, height = 18, units = "cm", dpi = 600, bg = "white")


# 5. FIGURE 2: MAFB AND MALB BY COHORT, REGION AND EDUCATION ----------------------------

# Regional values are unweighted means of the country values (each country counts equally).
# All countries in the sample are used here.
fig2_data <- bind_rows(
  cell |>
    group_by(region6, coh_start, cohort, edu) |>
    summarise(afb = mean(afb), alb = mean(alb), .groups = "drop") |>
    mutate(edu = as.character(edu)),
  cell_total |>
    group_by(region6, coh_start, cohort) |>
    summarise(afb = mean(afb), alb = mean(alb), .groups = "drop") |>
    mutate(edu = "Total")) |>
  pivot_longer(c(afb, alb), names_to = "timing", values_to = "age") |>
  mutate(timing  = recode(timing, afb = "MAFB (first birth)", alb = "MALB (last birth)"),
         region6 = factor(region6, levels = region_order),
         edu     = factor(edu, levels = c(edu_levels, "Total")),
         cohort  = factor(cohort, levels = cohort_order))

# Short cohort labels for the x axis, e.g. 1955-59.
cohort_short <- c("1935-44", "1945-49", "1950-54", "1955-59", "1960-64", "1965-69", "1970-74", "1975-79")

fig2 <- ggplot(fig2_data, aes(cohort, age, colour = edu, shape = edu, linetype = timing,
                              group = interaction(edu, timing))) +
  geom_line(aes(linewidth = edu == "Total")) +
  geom_point(size = 1.9) +
  facet_wrap(~ region6, ncol = 3, labeller = label_wrap_gen(width = 18)) +
  scale_x_discrete(labels = cohort_short) +
  scale_colour_manual(values = c(edu_cols, "Total" = "black"), name = NULL) +
  scale_shape_manual(values = c("No education" = 16, "Primary" = 17,
                                "Secondary & above" = 15, "Total" = 18), name = NULL) +
  scale_linetype_manual(values = c("MAFB (first birth)" = "22", "MALB (last birth)" = "solid"), name = NULL) +
  scale_linewidth_manual(values = c(`FALSE` = .7, `TRUE` = 1), guide = "none") +
  scale_y_continuous(breaks = seq(18, 40, 2)) +
  labs(x = "Birth cohort", y = "Mean age (years)") +
  theme_alb +
  theme(legend.box = "vertical",
        legend.spacing.y = unit(0, "pt"),
        legend.key.width = unit(1.1, "cm"),
        axis.text = element_text(size = 9),
        axis.text.x = element_text(angle = 90, hjust = 1, vjust = .5),
        panel.grid.major.x = element_blank(),
        panel.spacing = unit(.8, "lines")) +
  guides(colour = guide_legend(nrow = 1, order = 1),
         shape  = guide_legend(nrow = 1, order = 1),
         linetype = guide_legend(nrow = 1, order = 2,
                                 override.aes = list(colour = "black", shape = NA, linewidth = .7)))

ggsave(file.path(fig_dir, "Figure2_MAFB_MALB_cohort_education.png"), fig2,
       width = FIG_WIDTH, height = 15, units = "cm", dpi = 600, bg = "white")


# 6. DATA FOR THE DECOMPOSITIONS (FIGURES 3-5) --------------------------------------------

# Women in the 24 study countries born in the two cohorts that are compared.
dd <- d |>
  filter(country %in% study_countries, coh_start %in% c(COHORT_EARLY, COHORT_LATE)) |>
  mutate(period = if_else(coh_start == COHORT_EARLY, "early", "late"))

# MAFB, MALB and share of women in each education group, by country and cohort.
edu_group <- dd |>
  group_by(country, region6, period, edu) |>
  summarise(afb = wmean(afb, w), alb = wmean(alb, w), weight = sum(w), .groups = "drop") |>
  group_by(country, period) |>
  mutate(share = weight / sum(weight)) |>
  ungroup()


# 7. FIGURE 3: EDUCATION COMPOSITION AND MALB BY EDUCATION ------------------------------

# Row position of each country (same order as Figure 4; region names are empty rows).
row_pos <- tibble(country = ax$levels, y = seq_along(ax$levels))
y_rows  <- scale_y_continuous(breaks = row_pos$y, labels = ax$labels,
                              limits = c(.4, nrow(row_pos) + .6), expand = c(0, 0))

fig3_data <- edu_group |>
  left_join(row_pos, by = "country") |>
  mutate(cohort = if_else(period == "early", "1955-1959", "1970-1974"))

# Panel A: education shares; two bars per country (upper 1955-1959, lower 1970-1974).
fig3a_data <- fig3_data |> mutate(y = if_else(period == "early", y + .19, y - .19))

fig3a <- ggplot(fig3a_data, aes(share * 100, y, fill = fct_rev(edu))) +
  geom_col(orientation = "y", width = .34, colour = "white", linewidth = .15) +
  y_rows +
  scale_x_continuous(breaks = seq(0, 100, 25), expand = expansion(mult = c(0, .03))) +
  scale_fill_manual(values = edu_cols, breaks = edu_levels, name = NULL) +
  labs(title = "A. Education composition of women",
       subtitle = "Upper bar: 1955-59   Lower bar: 1970-74",
       x = "% of women", y = NULL)

# Panel B: MALB by education; open circle 1955-1959, filled circle 1970-1974.
fig3b_lines <- fig3_data |>
  group_by(country, edu, y) |>
  summarise(xmin = min(alb), xmax = max(alb), .groups = "drop")

fig3b <- ggplot(fig3_data, aes(alb, y)) +
  geom_segment(data = fig3b_lines, aes(x = xmin, xend = xmax, y = y, yend = y),
               inherit.aes = FALSE, colour = "grey55", linewidth = .5) +
  geom_point(aes(colour = edu, shape = cohort), fill = "white", size = 1.6, stroke = .6) +
  facet_wrap(~ edu, nrow = 1, labeller = label_wrap_gen(width = 11)) +
  y_rows +
  scale_x_continuous(breaks = c(30, 35, 40), limits = c(26, 41)) +
  scale_colour_manual(values = edu_cols, guide = "none") +
  scale_shape_manual(values = c("1955-1959" = 21, "1970-1974" = 19), guide = "none") +
  labs(title = "B. MALB by education",
       subtitle = "Open circle: 1955-59   Filled circle: 1970-74",
       x = "Mean age at last birth (years)", y = NULL)

fig3 <- (fig3a | fig3b) +
  plot_layout(widths = c(1, 1.25), guides = "collect") &
  theme_alb &
  theme(legend.key.size = unit(.38, "cm"),
        legend.text = element_text(size = 8.5),
        plot.title = element_text(size = 10, face = "bold"),
        plot.subtitle = element_text(size = 8.5, colour = "grey25"),
        plot.title.position = "plot",
        strip.text = element_text(size = 8),
        axis.text.x = element_text(size = 8.5),
        axis.title.x = element_text(size = 9.5),
        panel.grid.major.y = element_line(colour = "grey94", linewidth = .25),
        panel.grid.major.x = element_line(colour = "grey88", linewidth = .3),
        panel.spacing.x = unit(.8, "lines"),
        plot.margin = margin(2, 6, 2, 4))

# Country names only on panel A.
fig3[[1]] <- fig3[[1]] + theme(axis.text.y = element_text(face = ax$face, hjust = 0, size = 8),
                               panel.grid.major.y = element_blank())
fig3[[2]] <- fig3[[2]] + theme(axis.text.y = element_blank())

ggsave(file.path(fig_dir, "Figure3_education_composition_MALB.png"), fig3,
       width = FIG_WIDTH, height = 13.5, units = "cm", dpi = 600, bg = "white")


# 8. FIGURE 4: EDUCATION COMPOSITION VS WITHIN-EDUCATION CHANGE ---------------------------

# Symmetric Kitagawa decomposition of the change in MALB between the two cohorts:
#   composition    = sum over education of (change in share) x (average MALB of the two cohorts)
#   within-education = sum over education of (change in MALB) x (average share of the two cohorts)
# The two parts add up to the change in MALB of all women.

kitagawa <- edu_group |>
  select(country, region6, edu, period, alb, share) |>
  pivot_wider(names_from = period, values_from = c(alb, share)) |>
  mutate(composition_e = (share_late - share_early) * (alb_late + alb_early) / 2,
         within_e      = (alb_late - alb_early) * (share_late + share_early) / 2)

fig4_data <- kitagawa |>
  group_by(country, region6) |>
  summarise(composition = sum(composition_e), within = sum(within_e), .groups = "drop") |>
  mutate(total = composition + within)

# Check: total equals the change in MALB of all women (should be 0).
malb_all <- dd |>
  group_by(country, period) |>
  summarise(alb = wmean(alb, w), .groups = "drop") |>
  pivot_wider(names_from = period, values_from = alb) |>
  mutate(change = late - early)
summary(fig4_data$total - malb_all$change[match(fig4_data$country, malb_all$country)])

# Numbers for the text.
fig4_data |> summarise(mean_total = mean(total), mean_composition = mean(composition),
                       composition_percent = 100 * sum(composition) / sum(total))
print(fig4_data |> arrange(factor(region6, levels = region_order), total), n = Inf)

fig4_bars <- fig4_data |>
  pivot_longer(c(composition, within), names_to = "component", values_to = "years") |>
  mutate(component = recode(component, composition = "Education composition",
                            within = "Within-education change"))

fig4 <- ggplot(fig4_bars, aes(years, country)) +
  geom_vline(xintercept = 0, linetype = 2, linewidth = .4, colour = "grey40") +
  geom_col(aes(fill = component), width = .7) +
  geom_point(data = fig4_data, aes(total, country, shape = "Net change in MALB"),
             colour = "white", fill = "black", size = 2.2, stroke = .4) +
  scale_y_discrete(limits = ax$levels, labels = ax$labels, drop = FALSE) +
  scale_fill_manual(values = c("Education composition" = "#0072B2",
                               "Within-education change" = "#CC79A7"), name = NULL) +
  scale_shape_manual(values = c("Net change in MALB" = 23), name = NULL) +
  scale_x_continuous(breaks = seq(-4, 2, 1)) +
  labs(x = "Contribution to change in MALB (years),\n1955-1959 to 1970-1974 cohorts", y = NULL) +
  theme_alb +
  theme(legend.box = "vertical", legend.spacing.y = unit(0, "pt"),
        axis.text = element_text(size = 10),
        axis.text.y = element_text(face = ax$face, hjust = 0),
        panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "grey88", linewidth = .3)) +
  guides(fill = guide_legend(order = 1), shape = guide_legend(order = 2))

ggsave(file.path(fig_dir, "Figure4_composition_within_education.png"), fig4,
       width = FIG_WIDTH, height = 18, units = "cm", dpi = 600, bg = "white")


# 9. ENTRY, QUANTUM AND SPACING DECOMPOSITION (FIGURE 5 AND APPENDIX 3) -------------------

# MALB = MAFB + mean reproductive span, and the mean span is the sum over completed parity
# of (share of women at that parity) x (mean span at that parity). The change in MALB is
# split into:
#   entry   = change in MAFB
#   quantum = sum over parity of (change in parity share) x (average span of the two cohorts)
#   spacing = sum over parity of (change in span) x (average parity share of the two cohorts)

# Decomposition for one group of women (an education group or all women in a country).
# x: women of one country and group in the two cohorts.
entry_quantum_spacing <- function(x) {
  mafb <- x |> group_by(period) |> summarise(afb = wmean(afb, w), alb = wmean(alb, w))

  parity <- x |>
    group_by(period, parity_d) |>
    summarise(weight = sum(w), span = wmean(span, w), .groups = "drop") |>
    group_by(period) |>
    mutate(pi = weight / sum(weight)) |>
    ungroup() |>
    select(period, parity_d, pi, span) |>
    pivot_wider(names_from = period, values_from = c(pi, span)) |>
    # A parity not seen in one cohort has share 0 there; its span is taken from the other cohort.
    mutate(pi_early   = replace_na(pi_early, 0),
           pi_late    = replace_na(pi_late, 0),
           span_early = coalesce(span_early, span_late),
           span_late  = coalesce(span_late, span_early))

  tibble(entry   = mafb$afb[mafb$period == "late"] - mafb$afb[mafb$period == "early"],
         quantum = sum((parity$pi_late - parity$pi_early) * (parity$span_late + parity$span_early) / 2),
         spacing = sum((parity$span_late - parity$span_early) * (parity$pi_late + parity$pi_early) / 2),
         total   = mafb$alb[mafb$period == "late"] - mafb$alb[mafb$period == "early"])
}

# Run it for each country and education group, and for all women in each country.
eqs <- tibble()
for (cn in study_countries) {
  for (g in c(edu_levels, "All women")) {
    x <- dd |> filter(country == cn)
    if (g != "All women") x <- x |> filter(edu == g)
    eqs <- bind_rows(eqs, entry_quantum_spacing(x) |>
                       mutate(country = cn, region6 = x$region6[1], group = g))
  }
}
eqs <- eqs |> mutate(group = factor(group, levels = c(edu_levels, "All women")))

# Check: entry + quantum + spacing equals the change in MALB (should be 0).
summary(eqs$total - eqs$entry - eqs$quantum - eqs$spacing)

# Numbers for the text: average over countries by education group.
eqs |> group_by(group) |>
  summarise(entry = mean(entry), quantum = mean(quantum), spacing = mean(spacing), total = mean(total))

# Long format for the stacked bars.
eqs_bars <- eqs |>
  pivot_longer(c(entry, quantum, spacing), names_to = "component", values_to = "years") |>
  mutate(component = factor(component, levels = c("entry", "quantum", "spacing"),
                            labels = c("Entry", "Quantum", "Spacing")))


# 10. FIGURE 5: ENTRY, QUANTUM AND SPACING IN SIX SELECTED COUNTRIES -----------------------

# One country per region that follows the pattern of most countries in its region
# (Nigeria, Malawi, India). Central Africa and Latin America include two countries each;
# we show the one with the larger sample (Cameroon, Colombia). Indonesia is added as a
# contrasting case: it is the only country where education composition raised MALB.
selected <- c("Nigeria", "Cameroon", "Malawi", "Colombia", "India", "Indonesia")

group_short <- c("No education" = "No edu", "Primary" = "Primary",
                 "Secondary & above" = "Sec.+", "All women" = "All")

fig5_bars <- eqs_bars |> filter(country %in% selected) |>
  mutate(country = factor(country, levels = selected))
fig5_net  <- eqs |> filter(country %in% selected) |>
  mutate(country = factor(country, levels = selected))

fig5 <- ggplot(fig5_bars, aes(group, years)) +
  geom_hline(yintercept = 0, linewidth = .35, colour = "grey40") +
  geom_col(aes(fill = component), width = .7) +
  geom_point(data = fig5_net, aes(group, total, shape = "Net change in MALB"),
             colour = "white", fill = "black", size = 2.6, stroke = .5) +
  facet_wrap(~ country, ncol = 3, scales = "free_x") +    # education labels under every panel
  scale_x_discrete(labels = group_short, expand = expansion(add = .6)) +
  scale_y_continuous(breaks = seq(-6, 4, 1)) +
  scale_fill_manual(values = comp_cols, name = NULL) +
  scale_shape_manual(values = c("Net change in MALB" = 23), name = NULL) +
  labs(x = NULL, y = "Contribution to change in MALB (years),\n1955-1959 to 1970-1974 cohorts") +
  theme_alb +
  theme(legend.text = element_text(size = 9.5),
        axis.text.x = element_text(face = "bold", size = 7.5),
        axis.text.y = element_text(size = 8.5),
        axis.title.y = element_text(size = 9.5),
        strip.text = element_text(size = 9),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "grey88", linewidth = .3),
        panel.spacing = unit(.8, "lines")) +
  guides(fill = guide_legend(order = 1), shape = guide_legend(order = 2))

ggsave(file.path(fig_dir, "Figure5_entry_quantum_spacing_selected.png"), fig5,
       width = FIG_WIDTH, height = 14, units = "cm", dpi = 600, bg = "white")


# 11. APPENDIX 1: SHARE OF WOMEN WITH LAST BIRTH AT AGE 45-49 ----------------------------

# All women are aged 45-49 at interview, so a last birth at age 45 or older means a birth
# at ages 45-49. Women who give birth after the interview are not observed.
late_birth <- d |>
  filter(country %in% study_countries) |>
  mutate(late = if_else(alb >= 45, 1, 0)) |>
  group_by(country, region6, coh_start, cohort) |>
  summarise(percent = 100 * wmean(late, w), .groups = "drop")

# Numbers for the text: average over countries, by cohort and by region.
late_birth |> group_by(cohort) |> summarise(countries = n(), mean_percent = mean(percent))
late_birth |> filter(coh_start %in% c(COHORT_EARLY, COHORT_LATE)) |>
  group_by(region6, cohort) |> summarise(mean_percent = mean(percent), .groups = "drop")

app1 <- ggplot(late_birth, aes(cohort, country, fill = percent)) +
  geom_tile(colour = "white", linewidth = .3) +
  geom_text(aes(label = sprintf("%.1f", percent), colour = percent > 15), size = 2.9) +
  scale_colour_manual(values = c(`FALSE` = "black", `TRUE` = "white"), guide = "none") +
  scale_fill_viridis_c(name = "% of women with last birth at age 45-49", option = "plasma",
                       direction = -1, guide = guide_colourbar(title.position = "top", title.hjust = .5)) +
  scale_y_discrete(limits = ax$levels, labels = ax$labels, drop = FALSE) +
  labs(x = "Birth cohort", y = NULL) +
  theme_alb +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = .5, size = 9),
        axis.text.y = element_text(face = ax$face, hjust = 0, size = 9),
        panel.grid = element_blank(),
        legend.key.width = unit(.9, "cm"), legend.key.height = unit(.35, "cm"))

ggsave(file.path(fig_dir, "Appendix1_late_births.png"), app1,
       width = FIG_WIDTH, height = 17, units = "cm", dpi = 600, bg = "white")


# 12. APPENDIX 2: MALB ACROSS COHORTS BY COUNTRY AND EDUCATION ---------------------------

app2_data <- cell |>
  filter(country %in% study_countries) |>
  mutate(region6 = factor(region6, levels = region_order[region_order %in% region6]))

# Country name at the end of each line.
app2_labels <- app2_data |>
  group_by(country, edu) |>
  slice_max(coh_start, n = 1) |>
  ungroup()

app2 <- ggplot(app2_data, aes(coh_start, alb, group = country, colour = edu)) +
  geom_line(linewidth = .5, alpha = .8) +
  geom_point(size = .7) +
  geom_text_repel(data = app2_labels, aes(label = country), colour = "black",
                  size = 2.4, hjust = 0, direction = "y", xlim = c(1979, NA),
                  segment.colour = "grey70", segment.size = .25, min.segment.length = 0,
                  box.padding = .06, point.padding = .15, force = 2, max.overlaps = Inf, seed = 1) +
  facet_grid(region6 ~ edu, scales = "free_y",
             labeller = labeller(region6 = label_wrap_gen(14), edu = label_wrap_gen(20))) +
  scale_colour_manual(values = edu_cols, guide = "none") +
  scale_x_continuous(breaks = seq(1940, 1975, 5), labels = cohort_short,
                     expand = expansion(mult = c(.03, .62))) +
  scale_y_continuous(breaks = seq(26, 40, 2), expand = expansion(mult = .08)) +
  coord_cartesian(clip = "off") +
  labs(x = "Birth cohort", y = "Mean age at last birth (years)") +
  theme_alb +
  theme(axis.text = element_text(size = 8),
        axis.text.x = element_text(angle = 90, hjust = 1, vjust = .5),
        strip.text = element_text(size = 8),
        strip.text.y = element_text(angle = 270),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "grey90", linewidth = .3),
        panel.spacing.x = unit(.6, "lines"),
        panel.spacing.y = unit(.5, "lines"))

ggsave(file.path(fig_dir, "Appendix2_MALB_country_education.png"), app2,
       width = FIG_WIDTH, height = 18.5, units = "cm", dpi = 600, bg = "white")


# 13. APPENDIX 3: ENTRY, QUANTUM AND SPACING IN ALL 24 COUNTRIES -------------------------

app3 <- ggplot(eqs_bars, aes(years, country)) +
  geom_vline(xintercept = 0, linetype = 2, linewidth = .35, colour = "grey40") +
  geom_col(aes(fill = component), width = .72) +
  geom_point(data = eqs, aes(total, country, shape = "Net change in MALB"),
             colour = "white", fill = "black", size = 2.2, stroke = .4) +
  facet_grid(. ~ group, labeller = label_wrap_gen(width = 12)) +
  scale_y_discrete(limits = ax$levels, labels = ax$labels, drop = FALSE) +
  scale_fill_manual(values = comp_cols, name = NULL) +
  scale_shape_manual(values = c("Net change in MALB" = 23), name = NULL) +
  scale_x_continuous(breaks = seq(-4, 4, 2)) +
  labs(x = "Contribution to change in MALB (years), 1955-1959 to 1970-1974 cohorts", y = NULL) +
  theme_alb +
  theme(legend.text = element_text(size = 9.5),
        axis.text.y = element_text(face = ax$face, hjust = 0, size = 9),
        axis.text.x = element_text(size = 8.5),
        strip.text = element_text(size = 9),
        panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "grey88", linewidth = .3),
        panel.spacing.x = unit(.7, "lines")) +
  guides(fill = guide_legend(order = 1), shape = guide_legend(order = 2))

ggsave(file.path(fig_dir, "Appendix3_entry_quantum_spacing_all_countries.png"), app3,
       width = FIG_WIDTH, height = 19, units = "cm", dpi = 600, bg = "white")


# 14. APPENDIX 4: SENSITIVITY TO THE CHOICE OF COHORTS -------------------------------------

# Both decompositions are repeated for other pairs of cohorts. For each pair we keep the
# study countries with at least MIN_CELL women in every education group in both cohorts.
# Entry, quantum and spacing are averaged over the three education groups of a country.

decompose_cohorts <- function(c0, c1) {
  keep <- cell |>
    filter(country %in% study_countries, coh_start %in% c(c0, c1)) |>
    count(country) |>
    filter(n == 6) |>
    pull(country)

  x_all <- d |>
    filter(country %in% keep, coh_start %in% c(c0, c1)) |>
    mutate(period = if_else(coh_start == c0, "early", "late"))

  # Education composition vs within-education change.
  comp <- x_all |>
    group_by(country, region6, period, edu) |>
    summarise(alb = wmean(alb, w), weight = sum(w), .groups = "drop") |>
    group_by(country, period) |>
    mutate(share = weight / sum(weight)) |>
    ungroup() |>
    select(-weight) |>
    pivot_wider(names_from = period, values_from = c(alb, share)) |>
    group_by(country, region6) |>
    summarise(Composition = sum((share_late - share_early) * (alb_late + alb_early) / 2),
              `Within-education` = sum((alb_late - alb_early) * (share_late + share_early) / 2),
              .groups = "drop") |>
    mutate(Total = Composition + `Within-education`)

  # Entry, quantum and spacing for each education group, then the average per country.
  eq <- tibble()
  for (cn in keep) {
    for (g in edu_levels) {
      eq <- bind_rows(eq, entry_quantum_spacing(x_all |> filter(country == cn, edu == g)) |>
                        mutate(country = cn))
    }
  }
  eq <- eq |> group_by(country) |>
    summarise(Entry = mean(entry), Quantum = mean(quantum), Spacing = mean(spacing))

  left_join(comp, eq, by = "country") |>
    mutate(pair = paste0(c0, "-", substr(c0 + 4, 3, 4), " to ", c1, "-", substr(c1 + 4, 3, 4),
                         " (", length(keep), " countries)"),
           main = c0 == COHORT_EARLY & c1 == COHORT_LATE)
}

sens <- bind_rows(decompose_cohorts(1955, 1970),
                  decompose_cohorts(1960, 1970),
                  decompose_cohorts(1955, 1965),
                  decompose_cohorts(1950, 1970),
                  decompose_cohorts(1960, 1975))

# Numbers for the text: share of the change explained by education composition.
sens |> group_by(pair) |>
  summarise(countries = n(), total = mean(Total), composition = mean(Composition),
            composition_percent = 100 * sum(Composition) / sum(Total))

# Regional averages (and the average of all countries) for each pair of cohorts.
sens_reg <- bind_rows(sens, sens |> mutate(region6 = "All countries")) |>
  pivot_longer(c(Composition, `Within-education`, Total, Entry, Quantum, Spacing),
               names_to = "component", values_to = "years") |>
  group_by(region6, pair, main, component) |>
  summarise(years = mean(years), .groups = "drop") |>
  mutate(region6 = factor(region6, levels = rev(c("All countries", region_order))),
         pair = factor(pair, levels = unique(sens$pair)),
         component = factor(component, levels = c("Composition", "Within-education", "Total",
                                                  "Entry", "Quantum", "Spacing")))

pair_cols   <- setNames(c("black", "#0072B2", "#009E73", "#E69F00", "#CC79A7"), levels(sens_reg$pair))
pair_shapes <- setNames(c(18, 16, 17, 15, 4), levels(sens_reg$pair))

app4 <- ggplot(sens_reg, aes(years, region6, colour = pair, shape = pair)) +
  geom_vline(xintercept = 0, linetype = 2, linewidth = .35, colour = "grey40") +
  geom_point(aes(size = main), position = position_dodge(width = .6), alpha = .9) +
  facet_wrap(~ component, nrow = 2) +
  scale_colour_manual(values = pair_cols, name = "Cohorts compared") +
  scale_shape_manual(values = pair_shapes, name = "Cohorts compared") +
  scale_size_manual(values = c(`FALSE` = 1.6, `TRUE` = 2.6), guide = "none") +
  scale_y_discrete(labels = label_wrap_gen(16)) +
  labs(x = "Contribution to change in MALB (years)", y = NULL) +
  theme_alb +
  theme(legend.direction = "vertical",
        axis.text = element_text(size = 8.5),
        strip.text = element_text(size = 9),
        panel.grid.major.y = element_line(colour = "grey92", linewidth = .3),
        panel.spacing = unit(.8, "lines")) +
  guides(colour = guide_legend(ncol = 2), shape = guide_legend(ncol = 2))

ggsave(file.path(fig_dir, "Appendix4_cohort_sensitivity.png"), app4,
       width = FIG_WIDTH, height = 16, units = "cm", dpi = 600, bg = "white")

# End of file
