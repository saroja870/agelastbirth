rm(list=ls())
# ============================================================
# EDUCATION AND AGE AT LAST BIRTH (ALB): ANALYSIS + FIGURES
# Data: all DHS birth-history files available since 1986
# Main sample: mothers aged 45-49 at interview
# ============================================================

# 0. PACKAGES AND PATHS ---------------------------------------------------------
library(tidyverse)
library(arrow)
library(patchwork)
library(ggrepel)
library(lme4)
library(ggeffects)

dir.create("Output", showWarnings = FALSE)
dir.create("Figures", showWarnings = FALSE)

wmean <- function(x, w) weighted.mean(x, w, na.rm = TRUE)
PARITY_TOP <- 10L                        # 10 means "10 or more"; increase if cells are large enough
MIN_CELL   <- 30L                       # minimum women per country x cohort x education cell

# 1. READ AND PREPARE DATA ------------------------------------------------------
ana <- read_rds("../Data/alb_analysis_ready.rds") |> as_tibble()

west_africa    <- c("Benin","Burkina Faso","Cote d'Ivoire","Gambia","Ghana","Guinea","Liberia",
                    "Mali","Niger","Nigeria","Senegal","Sierra Leone","Togo")
central_africa <- c("Cameroon","Central African Republic","Chad","Congo","Congo Democratic Republic",
                    "Gabon","Sao Tome and Principe")
east_africa    <- c("Burundi","Comoros","Ethiopia","Kenya","Madagascar","Malawi","Mozambique",
                    "Rwanda","Tanzania","Uganda","Zambia","Zimbabwe")
southern_africa<- c("Eswatini","Lesotho","Namibia","South Africa")
lac            <- c("Bolivia","Brazil","Colombia","Dominican Republic","Guatemala","Guyana","Haiti",
                    "Honduras","Nicaragua","Paraguay","Peru")
asia           <- c("Afghanistan","Bangladesh","Cambodia","India","Indonesia","Maldives","Myanmar",
                    "Nepal","Pakistan","Philippines","Timor-Leste","Vietnam")


keep_regions <- c("West Africa", "Central Africa", "East Africa", "Southern Africa",
                  "Latin America & Caribbean", "South & Southeast Asia")


d <- ana |>
  mutate(survey = str_extract(uid, "^[^_]+"),
         region6 = case_when(country %in% west_africa ~ "West Africa",
                             country %in% central_africa ~ "Central Africa",
                             country %in% east_africa ~ "East Africa",
                             country %in% southern_africa ~ "Southern Africa",
                             country %in% lac ~ "Latin America & Caribbean",
                             country %in% asia ~ "South & Southeast Asia",
                             TRUE ~ NA_character_),
         coh_start = case_when(coh_start < 1940 ~ 1940,
                               TRUE ~ floor(coh_start / 10) * 10),
         cohort = case_when(coh_start == 1940 ~ "1935-1949",
                            TRUE ~ paste0(coh_start, "-", coh_start + 9)),
         parity_d = pmin(as.integer(v201), PARITY_TOP),
         edu = factor(edu, levels = c("No education", "Primary", "Secondary & above"))) |>filter(!is.na(region6),
         coh_start %in% c(1940, 1950, 1960, 1970),
         v012 %in% 45:49, v201 >= 1, wt > 0,
         !is.na(afb), !is.na(alb), !is.na(span), span >= 0) |>
  group_by(survey, country, cohort, edu) |>
  mutate(w = wt / sum(wt, na.rm = TRUE)) |>
  ungroup()



# Check whether uid uniquely identifies each woman.

d |> summarise(rows = n(),unique_uid = n_distinct(uid),duplicate_rows = n() - n_distinct(uid))

sample_cell <- d |>
  group_by(country, region6, cohort, edu) |>
  summarise(n = n(), surveys = n_distinct(survey), .groups = "drop") |>
  arrange(region6, country, cohort, edu)

sample_wide <- sample_cell |>
  select(country, region6, cohort, edu, n) |>
  pivot_wider(names_from = edu, values_from = n, values_fill = 0) |>
  arrange(region6, country, cohort)



# 2. SAMPLE DESCRIPTION ---------------------------------------------------------

# Count women, countries and surveys in the analytical sample.

sample_summary <- d |>
  summarise(women = n_distinct(uid), countries = n_distinct(country), surveys = n_distinct(survey),
            earliest_interview = min(int_year), latest_interview = max(int_year))

country_sample <- d |>
  group_by(region6, country) |>
  summarise(women = n_distinct(uid), surveys = n_distinct(survey),
            first_year = min(int_year), last_year = max(int_year), .groups = "drop") |>
  arrange(region6, country)

# write_csv(sample_summary, "../Output/sample_summary.csv")
# write_csv(country_sample, "../Output/country_sample.csv")

with(country_sample,table(region6))



# 3. COUNTRY x COHORT x EDUCATION ESTIMATES ------------------------------------

# Calculate AFB, ALB, reproductive span and mean parity for each
# country x cohort x education group. Drop cells with fewer than 30 women.

cell <- d |>
  group_by(country, region6, coh_start, cohort, edu) |>
  summarise(n = n(), surveys = n_distinct(survey), afb = wmean(afb, w), alb = wmean(alb, w),
            span = wmean(span, w), mean_parity = wmean(v201, w), .groups = "drop") |>
  filter(n >= MIN_CELL)

# write_parquet(cell, "../Output/country_cohort_education_estimates.parquet")
# write_csv(cell, "../Output/country_cohort_education_estimates.csv")



# 4. # FIGURE 1: AFB AND ALB ACROSS COHORTS -----------------------------------------

# # Calculate country-level AFB and ALB for each cohort.
# 
f1_country <- d |>
  group_by(country, region6, coh_start, cohort, edu) |>
  summarise(n = n(),afb = wmean(afb, w),alb = wmean(alb, w),
            .groups = "drop") |>filter(n >= MIN_CELL)


# Average country estimates within each region.
# Each country contributes equally to the regional mean.

f1_region <- f1_country |>group_by(region6, coh_start, cohort, edu) |>
  summarise(afb = mean(afb, na.rm = TRUE),
            alb = mean(alb, na.rm = TRUE),
            countries = n_distinct(country),
            .groups = "drop")

# Order regions 

region_order <- c("West Africa", "Central Africa", "East Africa",
                  "Southern Africa", "Latin America & Caribbean",
                  "South & Southeast Asia")


# Reshape AFB and ALB and apply the regional order.

f1_plot <- f1_region |>mutate(region6 = factor(region6, levels = region_order)) |>
  pivot_longer(c(afb, alb), names_to = "timing", values_to = "age") |>
  mutate(timing = recode(timing, afb = "MAFB", alb = "MALB"))

# Plot AFB and ALB by education within each region.

ggplot(f1_plot, aes(x = cohort, y = age, colour = edu, linetype = timing, shape = edu,
                    group = interaction(edu, timing))) +
  geom_line(linewidth = .8) +
  geom_point(size = 2.2) +
  facet_wrap(~region6) +
  scale_linetype_manual(values = c(MAFB = 2, MALB = 1)) +
  labs(x = "Birth cohort", y = "Mean age at first and last birth",
       colour = "Education", shape = "Education", linetype = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        axis.text = element_text(colour = "black", size = 12),
        axis.text.x = element_text(angle = 45, hjust = 1))


with(f1_region,table(region6,countries))


write_csv(f1_plot, "../Output/fig1_reg_edu_cohort.csv")

list(unique(f1_country$country)) #total country
list(unique(cell$country))
sum(cell$n) #total sample size

# 5. # FIGURE 2: COUNTRY CHANGE IN ALB -----------------------------------------------

# Calculate change in ALB between the 1940-1949 and 1970-1979 cohorts
# for each country and education group.

f2 <- cell |> filter(coh_start %in% c(1950, 1970), !is.na(country)) |>
  select(country, region6, coh_start, edu, alb) |>
  pivot_wider(names_from = coh_start, values_from = alb, names_prefix = "alb_") |>
  filter(!is.na(alb_1950), !is.na(alb_1970)) |>
  mutate(change = alb_1970 - alb_1950)


# Keep only countries observed in all three education groups.

f2_country <- f2 |>count(country, name = "n_edu") |>filter(n_edu == 3) |>pull(country)

f2 <- f2 |>filter(country %in% f2_country)

# Order countries according to the ALB change among women with no education.
# The same order is used in all three panels.

country_order <- f2 |>
  filter(edu == "No education") |> mutate(region6 = factor(region6, levels = region_order)) |>
  arrange(region6, change) |>pull(country)

f2 <- f2 |>mutate(region6 = factor(region6, levels = region_order),
         country = factor(country, levels = rev(country_order)))


# Plot the same countries on the same row in all three education panels.

ggplot(f2, aes(x = change, y = country, colour = region6, shape = region6)) +
  geom_vline(xintercept = 0, linetype = 2, colour = "grey50") +
  geom_point(size = 2.5) +
  facet_grid(. ~ edu) +
  labs(x = "Change in mean age at last birth, 1950-1959 to 1970-1979 (years)",
       y = NULL, colour = "Region", shape = "Region") +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE),
         shape = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", legend.title = element_blank(),
        axis.text = element_text(colour = "black", size = 10),
        strip.text = element_text(colour = "black", size = 11))


# write.csv(f2,"../Output/fig2_chort_diff_edu_cnt.csv")

all_countries <- cell |> distinct(country) |> pull(country) ##all countries from fig1
used_countries <- f2 |> distinct(country) |> pull(country)##used countries in fig2, since countries should include  both 194-49, 190-79 cohorts
setdiff(all_countries, used_countries) #dropped countries

# 6. ENTRY, QUANTUM AND PACE DECOMPOSITION -------------------------------------

# Keep countries that have observations for both 1950-1959 and 1970-1979
# and for all three education groups.

decomp_countries <- cell |>filter(coh_start %in% c(1950, 1970)) |>
  distinct(country, coh_start, edu) |>count(country, name = "n_cells") |>
  filter(n_cells == 6) |>pull(country)


# Calculate mean AFB and ALB for the two cohorts.

totals <- d |>filter(country %in% decomp_countries, coh_start %in% c(1950, 1970)) |>
  group_by(country, region6, coh_start, edu) |>
  summarise(afb = wmean(afb, w), alb = wmean(alb, w), .groups = "drop")


# Calculate parity distribution and reproductive span within each parity.

parity_span <- d |> filter(country %in% decomp_countries, coh_start %in% c(1950, 1970)) |>
  group_by(country, region6, coh_start, edu, parity_d) |>
  summarise(weight = sum(w), span = wmean(span, w), .groups = "drop") |>
  group_by(country, region6, coh_start, edu) |>
  mutate(pi = weight / sum(weight)) |>
  ungroup()


# Put the 1950s and 1970s AFB and ALB estimates side by side.

totals_wide <- totals |>pivot_wider(names_from = coh_start, values_from = c(afb, alb), names_prefix = "c")


# Put the 1950 and 1970 parity-specific distributions and reproductive spans
# on the same row for each country, education group, and parity.

parity_wide <- parity_span |>
  select(country, region6, coh_start, edu, parity_d, pi, span) |>
  pivot_wider(names_from = coh_start, values_from = c(pi, span), names_prefix = "c") |>
  mutate(pi_c1950 = replace_na(pi_c1950, 0),# If a parity category is absent in one cohort, its population share is zero.
         pi_c1970 = replace_na(pi_c1970, 0),
         span_c1950 = coalesce(span_c1950, span_c1970), #For the missing parity-specific span, use the observed span from the other cohort
         span_c1970 = coalesce(span_c1970, span_c1950))  # so that the parity category can still be included in the decomposition.

# Calculate the quantum and pace contributions.

decomp_parity <- parity_wide |>group_by(country, region6, edu) |>
  summarise(quantum = sum((pi_c1970 - pi_c1950) * (span_c1970 + span_c1950) / 2, na.rm = TRUE),
            pace = sum((span_c1970 - span_c1950) * (pi_c1970 + pi_c1950) / 2, na.rm = TRUE),
            .groups = "drop")


# Add the entry contribution and total observed change in ALB.

change_decomp <- totals_wide |>left_join(decomp_parity, by = c("country", "region6", "edu")) |>
  mutate(entry = afb_c1970 - afb_c1950,
         total = alb_c1970 - alb_c1950,
         check = total - entry - quantum - pace)


summary(change_decomp$check)

# Average country-level contributions within each region.
# Each country contributes equally.

f3 <- change_decomp |>group_by(region6, edu) |>summarise(entry = mean(entry, na.rm = TRUE),
            quantum = mean(quantum, na.rm = TRUE),
            pace = mean(pace, na.rm = TRUE),
            total = mean(total, na.rm = TRUE),
            countries = n_distinct(country),
            .groups = "drop")

# Order regions by total ALB change among women with no education.

region_order <- f3 |>filter(edu == "No education") |>arrange(desc(total)) |>pull(region6)

f3 <- f3 |> mutate(region6 = factor(region6, levels = rev(region_order)))

# Reshape the three decomposition components for plotting.

f3_plot <- f3 |>pivot_longer(c(entry, quantum, pace), names_to = "component", values_to = "years") |>
  mutate(component = recode(component,
                            entry = "Entry",
                            quantum = "Quantum",
                            pace = "Pace"),component = factor(component, levels = c("Entry", "Quantum", "Pace")))

#6.1 #FIGURE 3: ENTRY, QUANTUM AND PACE CONTRIBUTIONS -------------------------------

# Bars show the contribution of each demographic component.
# Diamonds show the total observed change in ALB.

 ggplot(f3_plot, aes(x = years, y = region6, fill = component)) +
  geom_col(width = .65) +
  geom_point(data = f3, aes(x = total, y = region6),
             inherit.aes = FALSE, shape = 18, size = 3) +
  geom_vline(xintercept = 0, linetype = 2, colour = "grey50") +
  facet_grid(. ~ edu) +
  labs( x = "Contribution to change in MALB (in years)between 
        1950-1959 to 1970-1979 birth cohorts of women",
       y = NULL, fill = "Component") +
  scale_fill_manual(values = c("Entry"="#E69F00","Quantum"="#CC79A7","Pace"="#666666"))+
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom",
        axis.text = element_text(colour = "black", size = 11),
        strip.text = element_text(colour = "black", size = 11))



write.csv(f3_plot,"../Output/fig3_decompose_region.csv")


# 7. FIGURE 4: COUNTRY PATHWAYS TO REPRODUCTIVE COMPLETION ---------------------

# Combine entry and pace into one timing contribution.
# Total change in ALB is therefore quantum + timing.

f4 <- change_decomp |>mutate(timing = entry + pace)

# Label countries with the largest absolute changes in ALB within each
# education group.

f4_labels <- f4 |>group_by(edu) |>
  slice_max(abs(total), n = 5, with_ties = FALSE) |>ungroup()

# Plot the quantum contribution against the combined contribution of
# entry and pace. The diagonal line represents no change in ALB.

 ggplot(f4, aes(x = quantum, y = timing, colour = region6,shape=region6)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_vline(xintercept = 0, colour = "grey70") +
  geom_abline(slope = -1, intercept = 0, linetype = 2, colour = "grey40") +
  geom_point(size = 2.5, alpha = .85) +
  geom_text_repel(data = f4_labels, aes(label = country),
                  size = 3, max.overlaps = Inf, show.legend = FALSE) +
  facet_grid(. ~ edu) +
  labs(x = "Quantum contribution to change in MALB (years)",
       y = "Entry + pace contribution to change in MALB (years)",
       colour = "Region",shape="Region") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",legend.title = element_blank(),
        axis.text = element_text(colour = "black", size = 11),
        strip.text = element_text(colour = "black", size = 11))


 write.csv(f4,"../Output/fig4_decompose_cnt.csv")
 

 # 9. EDUCATIONAL DIFFERENCES IN ALB --------------------------------------------
 
 # Keep countries where all three education groups are observed
 # for the 1970-1979 birth cohort.
 
 edu_countries <- cell |>
   filter(coh_start == 1970) |>
   distinct(country, region6, edu) |>
   count(country, region6, name = "n_edu") |>
   filter(n_edu == 3) |>
   pull(country)
 
 
 # Calculate mean ALB for each country and education group.
 
 edu_alb <- cell |>
   filter(coh_start == 1970, country %in% edu_countries) |>
   select(country, region6, edu, alb)
 
 
 # Calculate the parity distribution and mean ALB within each parity
 # for each country and education group.
 
 edu_parity <- d |>
   filter(coh_start == 1970, country %in% edu_countries) |>
   group_by(country, region6, edu, parity_d) |>
   summarise(weight = sum(w), alb_p = wmean(alb, w), .groups = "drop") |>
   group_by(country, region6, edu) |>
   mutate(pi = weight / sum(weight)) |>
   ungroup()
 
 
 
 # PRIMARY VS NO EDUCATION -------------------------------------------------------
 
 # Calculate the observed ALB difference: primary minus no education.
 
 gap_p_ne_obs <- edu_alb |>
   filter(edu %in% c("No education", "Primary")) |>
   pivot_wider(names_from = edu, values_from = alb) |>
   mutate(observed = Primary - `No education`,
          comparison = "Primary vs No education") |>
   select(country, region6, observed, comparison)
 
 
 # Decompose the difference into parity composition and within-parity timing.
 
 gap_p_ne_decomp <- edu_parity |>
   filter(edu %in% c("No education", "Primary")) |>
   mutate(group = if_else(edu == "Primary", "high", "low")) |>
   select(country, region6, parity_d, group, pi, alb_p) |>
   pivot_wider(names_from = group, values_from = c(pi, alb_p)) |>
   mutate(pi_low = replace_na(pi_low, 0),
          pi_high = replace_na(pi_high, 0),
          alb_p_low = coalesce(alb_p_low, alb_p_high),
          alb_p_high = coalesce(alb_p_high, alb_p_low)) |>
   group_by(country, region6) |>
   summarise(composition = sum((pi_high - pi_low) * (alb_p_high + alb_p_low) / 2, na.rm = TRUE),
             within = sum((alb_p_high - alb_p_low) * (pi_high + pi_low) / 2, na.rm = TRUE),
             .groups = "drop")
 
 
 # Join the observed and parity-standardized differences.
 
 gap_p_ne <- gap_p_ne_obs |>
   left_join(gap_p_ne_decomp, by = c("country", "region6")) |>
   mutate(standardized = within)
 
 
 
 # SECONDARY+ VS PRIMARY ---------------------------------------------------------
 
 # Calculate the observed ALB difference: secondary+ minus primary.
 
 gap_s_p_obs <- edu_alb |>
   filter(edu %in% c("Primary", "Secondary & above")) |>
   pivot_wider(names_from = edu, values_from = alb) |>
   mutate(observed = `Secondary & above` - Primary,
          comparison = "Secondary+ vs Primary") |>
   select(country, region6, observed, comparison)
 
 
 # Decompose the difference into parity composition and within-parity timing.
 
 gap_s_p_decomp <- edu_parity |>
   filter(edu %in% c("Primary", "Secondary & above")) |>
   mutate(group = if_else(edu == "Secondary & above", "high", "low")) |>
   select(country, region6, parity_d, group, pi, alb_p) |>
   pivot_wider(names_from = group, values_from = c(pi, alb_p)) |>
   mutate(pi_low = replace_na(pi_low, 0),
          pi_high = replace_na(pi_high, 0),
          alb_p_low = coalesce(alb_p_low, alb_p_high),
          alb_p_high = coalesce(alb_p_high, alb_p_low)) |>
   group_by(country, region6) |>
   summarise(composition = sum((pi_high - pi_low) * (alb_p_high + alb_p_low) / 2, na.rm = TRUE),
             within = sum((alb_p_high - alb_p_low) * (pi_high + pi_low) / 2, na.rm = TRUE),
             .groups = "drop")
 
 
 # Join the observed and parity-standardized differences.
 
 gap_s_p <- gap_s_p_obs |>
   left_join(gap_s_p_decomp, by = c("country", "region6")) |>
   mutate(standardized = within)
 
 
 
 # SECONDARY+ VS NO EDUCATION ----------------------------------------------------
 
 # Calculate the observed ALB difference: secondary+ minus no education.
 
 gap_s_ne_obs <- edu_alb |>
   filter(edu %in% c("No education", "Secondary & above")) |>
   pivot_wider(names_from = edu, values_from = alb) |>
   mutate(observed = `Secondary & above` - `No education`,
          comparison = "Secondary+ vs No education") |>
   select(country, region6, observed, comparison)
 
 
 # Decompose the difference into parity composition and within-parity timing.
 
 gap_s_ne_decomp <- edu_parity |>
   filter(edu %in% c("No education", "Secondary & above")) |>
   mutate(group = if_else(edu == "Secondary & above", "high", "low")) |>
   select(country, region6, parity_d, group, pi, alb_p) |>
   pivot_wider(names_from = group, values_from = c(pi, alb_p)) |>
   mutate(pi_low = replace_na(pi_low, 0),
          pi_high = replace_na(pi_high, 0),
          alb_p_low = coalesce(alb_p_low, alb_p_high),
          alb_p_high = coalesce(alb_p_high, alb_p_low)) |>
   group_by(country, region6) |>
   summarise(composition = sum((pi_high - pi_low) * (alb_p_high + alb_p_low) / 2, na.rm = TRUE),
             within = sum((alb_p_high - alb_p_low) * (pi_high + pi_low) / 2, na.rm = TRUE),
             .groups = "drop")
 
 
 # Join the observed and parity-standardized differences.
 
 gap_s_ne <- gap_s_ne_obs |>
   left_join(gap_s_ne_decomp, by = c("country", "region6")) |>
   mutate(standardized = within)
 
 
 
 # COMBINE THE THREE EDUCATIONAL COMPARISONS -------------------------------------
 
 # Combine all three comparisons and set their panel order.
 
 edu_gap <- bind_rows(gap_p_ne, gap_s_p, gap_s_ne) |>
   mutate(comparison = factor(comparison,
                              levels = c("Primary vs No education",
                                         "Secondary+ vs Primary",
                                         "Secondary+ vs No education")))
 
 
 # Check that the decomposition reproduces the observed educational gap.
 # Values should be approximately zero.
 
 summary(edu_gap$observed - edu_gap$composition - edu_gap$within)
 
 
 
 # ORDER REGIONS AND COUNTRIES ---------------------------------------------------
 
 # Within each region, order countries by the observed secondary+ versus
 # no education ALB difference.
 
 country_order <- edu_gap |>
   filter(comparison == "Secondary+ vs No education") |>
   mutate(region6 = factor(region6, levels = region_order)) |>
   arrange(region6, observed) |>
   pull(country)
 
 
 # Apply the same region and country order to all three panels.
 # rev() makes East Africa appear at the top of the plot.
 
 edu_gap <- edu_gap |>
   mutate(region6 = factor(region6, levels = region_order),
          country = factor(country, levels = rev(country_order)))
 
 
 
 # 10. FIGURE 5: EDUCATIONAL DIFFERENCES BEFORE AND AFTER STANDARDIZATION --------
 
 # Reshape the observed and parity-standardized differences for plotting.
 
 # Reshape observed difference and within-parity component for plotting.
 
 f5_points <- edu_gap |>
   select(country, region6, comparison, observed, standardized) |>
   pivot_longer(c(observed, standardized), names_to = "gap", values_to = "years") |>
   mutate(gap = recode(gap, observed = "Observed MALB difference",
                       standardized = "Within-parity timing contribution"),
          gap = factor(gap, levels = c("Observed MALB difference", "Within-parity timing contribution")))
 
 
 # Plot decomposition of educational differences in MALB.
 
 ggplot() +
   geom_vline(xintercept = 0, linetype = 2, colour = "grey50") +
   geom_segment(data = edu_gap |> filter(comparison == "Secondary+ vs No education"),
                aes(x = observed, xend = standardized, y = country, yend = country),
                colour = "grey70", linewidth = .6) +
   geom_point(data = f5_points |> filter(comparison == "Secondary+ vs No education"),
              aes(x = years, y = country, colour = region6, shape = gap), size = 2.5) +
   scale_shape_manual(values = c("Observed MALB difference" = 16,
                                 "Within-parity timing contribution" = 17)) +
   guides(shape = guide_legend(order = 1, nrow = 1),
          colour = guide_legend(order = 2, nrow = 2, byrow = TRUE)) +
   labs(x = "Difference in MALB (in years) between 
        Secondary & above and No education",
        y = NULL, colour = "Region", shape = NULL) +
   theme_minimal(base_size = 12) +
   theme(legend.position = "bottom", legend.box = "vertical", legend.title = element_blank(),
         legend.text = element_text(size = 9),
         axis.text = element_text(colour = "black", size = 10))


 
  # write.csv(edu_gap |> filter(comparison == "Secondary+ vs No education"),"../Output/fig5_decompose_cnt_edu_1970.csv")
 
 # write_parquet(edu_gap, "Output/education_gap_parity_decomposition.parquet")
 
   
 
 #11.Figure6: CFR vs ALB  Show the relationship between completed parity and ALB in the latest cohort.----------------
 # Each point represents a country.
 
 # Keep the 1970-1979 cohort. Each point represents one country.
 
 f_parity <- cell |> filter(coh_start == 1970)
 
 # Within each education group, estimate the relationship between mean parity
 # and ALB and calculate how far each country lies from that relationship.
 
 f_resid <- f_parity |>group_by(edu) |>
   group_modify(~ .x |>
                  mutate(resid = residuals(lm(alb ~ mean_parity, data = .x)))) |> ungroup()
 
 
 # Label the 8 countries that differ most from the general relationship
 # within each education group.
 
 f_labels <- f_resid |>group_by(edu) |>
   slice_max(order_by = abs(resid), n = 8, with_ties = FALSE) |> ungroup()
 
 
 # Plot mean completed parity against mean ALB.
 
 ggplot(f_resid, aes(x = mean_parity, y = alb, colour = region6)) +
   geom_point(size = 2.5, alpha = .8) +
   geom_text_repel(data = f_labels, aes(label = country),
                   size = 3, max.overlaps = Inf, show.legend = FALSE) +
   facet_grid(. ~ edu) +
   labs(x = "Mean completed parity",
        y = "Mean age at last birth",
        colour = "Region") +
   theme_minimal(base_size = 12) +
   theme(legend.position = "bottom",
         axis.text = element_text(colour = "black", size = 10),
         strip.text = element_text(colour = "black", size = 11))
 
 
 
 
 
 
 
  # country trend Keep countries with at least three DHS survey--------------------------
 
 country_3plus <- d |>distinct(country, survey) |>count(country, name = "n_surveys") |>
   filter(n_surveys >= 3)
 
 
 # Keep ALB estimates for countries with at least three surveys.
 
 f_country_trend <- cell |>semi_join(country_3plus, by = "country")
 
 
 # Plot country-level cohort trajectories in ALB.
 # Each line represents one country.
 
 ggplot(f_country_trend,
        aes(x = coh_start, y = alb, colour = edu,shape=edu,
            group = interaction(country, edu))) +
   geom_line(alpha = .55, linewidth = 1) +
   geom_point() +
   facet_wrap(facets= "country") +
   labs(x = "Birth cohort of women",
        y = "Mean age at last birth",
        colour = "Education",shape = "Education") +
   theme_minimal(base_size = 12) +
   theme(legend.position = "bottom",axis.text.x = element_text(angle=90,hjust=1),
         axis.text = element_text(colour = "black", size = 10),
         strip.text = element_text(colour = "black", size = 11))
 
 
 
 
 
 
 
 
 
 
 f6 <- change_decomp |> mutate(region6 = factor(region6, levels = c(
     "West Africa", "Central Africa", "East Africa",
     "Southern Africa", "Latin America & Caribbean",
     "South & Southeast Asia" )))
 
 ggplot(f6, aes(x = entry, y = pace, colour = region6, shape = region6)) +
   geom_vline(xintercept = 0, linetype = 2, colour = "grey60") +
   geom_hline(yintercept = 0, linetype = 2, colour = "grey60") +
   geom_point(size = 2.7, alpha = .85) +
   facet_grid(. ~ edu) +
   guides(shape = guide_legend(order = 2, nrow = 2),
          colour = guide_legend(order = 2, nrow = 2, byrow = TRUE)) +
   labs(x = "Entry contribution to change in MALB (years)",
        y = "Pace contribution to change in MALB (years)",
        colour = "Region", shape = "Region") +
   theme_minimal(base_size = 12) +
   theme(legend.position = "bottom",
         legend.title = element_blank(),
         axis.text = element_text(colour = "black", size = 11),
         strip.text = element_text(colour = "black", size = 11))
 
 
 
 
 change_decomp |>
   mutate(pattern = case_when(
     entry > 0 & pace < 0 ~ "Later entry + compression",
     entry > 0 & pace >= 0 ~ "Later entry + extension",
     entry <= 0 & pace < 0 ~ "Earlier entry + compression",
     entry <= 0 & pace >= 0 ~ "Earlier entry + extension"
   )) |>
   count(edu, pattern) |>
   group_by(edu) |>
   mutate(percent = 100 * n / sum(n))

 
 
 
 
 
 
 
 
 
 edu_gap_cohort <- cell |>
   filter(edu %in% c("No education", "Secondary & above")) |>
   select(country, region6, coh_start, cohort, edu, afb, alb, span) |>
   pivot_wider(names_from = edu, values_from = c(afb, alb, span)) |>
   drop_na(`afb_No education`, `afb_Secondary & above`,
           `alb_No education`, `alb_Secondary & above`) |>
   mutate(
     gap_afb  = `afb_Secondary & above` - `afb_No education`,
     gap_alb  = `alb_Secondary & above` - `alb_No education`,
     gap_span = `span_Secondary & above` - `span_No education` )

 

 
 edu_gap_region <- edu_gap_cohort |>
   group_by(region6, coh_start, cohort) |>
   summarise(gap_afb = mean(gap_afb, na.rm = TRUE),
     gap_alb = mean(gap_alb, na.rm = TRUE),
     gap_span = mean(gap_span, na.rm = TRUE),
     countries = n_distinct(country),
     .groups = "drop" ) |>
   mutate(region6 = factor(region6, levels = region_order)) 

 
 
 gap_plot <- edu_gap_region |>
   select(region6, cohort, gap_afb, gap_alb) |>
   pivot_longer(c(gap_afb, gap_alb), names_to = "measure", values_to = "gap") |>
   mutate(measure = recode(measure, gap_afb = "Age at first birth", gap_alb = "Age at last birth"))
 

 ggplot(edu_gap_region, aes(x = cohort, y = gap_span, group = region6, colour=region6))+
   geom_hline(yintercept = 0, linetype = 3, colour = "grey60") +
   geom_line(linewidth = .9) + geom_point(size = 2.5) +
   # facet_wrap(~region6) +
   labs(x = "Birth cohort",
        y = "Difference in reproductive span: Secondary & above − No education (years)") +
   theme_minimal(base_size = 12) +
   theme(axis.text = element_text(colour = "black", size = 10),
         axis.text.x = element_text(angle = 45, hjust = 1), legend.title = element_blank(), 
         legend.position="bottom",
         strip.text = element_text(colour = "black", size = 11))
 
 
 
 
 
 
 
 
 
 
 
 
 