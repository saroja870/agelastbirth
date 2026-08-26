
rm (list = ls())

Sys.setenv(LANGUAGE = "en")
{
  packages <- c("ggplot2", "readxl", "tidyverse", "foreign","data.table","jtools","lme4","rdhs",
                "haven","questionr","readr", "ggeffects")
  # Install packages that are not yet installed
  installed_packages <- packages %in% rownames(installed.packages())
  if (any(installed_packages == FALSE)) {
    install.packages(packages[!installed_packages])
  }
  
  # Packages loading
  invisible(lapply(packages, library, character.only = TRUE))
}


dt<-readRDS("data/br_updateddhs_jan2026.rds")
colnames(dt)

##1. Tidy data----------------------------
{
  
  dt<-dt%>%mutate(DHS_CountryCode=country)
  region<-dhs_surveys(returnFields = c("CountryName","RegionName","DHS_CountryCode"))%>%unique()
  dt<-setDT(dt);setDT(region)
  dt<-region[dt,on="DHS_CountryCode"]
  
  dt<-dt[,`:=`(country=CountryName)]; dt<-data.frame(dt)
  
  summary(unique(dt$v008))
  
  setDT(dt)
  
  #  CMC -> year/month and year from CMC
  
  cmc_year  <- function(cmc) ifelse(is.na(cmc), NA_integer_, 1900L + (cmc - 1L) %/% 12L)
  cmc_month <- function(cmc) ifelse(is.na(cmc), NA_integer_, 1L    + (cmc - 1L) %% 12L)
  
  
  #  Validate v011 (DOB CMC) and v008 (interview CMC) ONLY
  #    (Use internal consistency with v012 if available; otherwise skip)
  
  dt[, v011_ok := !is.na(v011) & v011 >= 1L]
  dt[, v008_ok := !is.na(v008) & v008 >= 1L]
  dt[, cmc_ok  := v011_ok & v008_ok & (v011 <= v008)]   # DOB must be <= interview date
  
  # Optional (recommended): tighten with age consistency if v012 exists
  if ("v012" %in% names(dt)) {
    dt[, cmc_ok := cmc_ok & !is.na(v012) & abs(((v008 - v011)/12) - v012) <= 1]
  }
  
  
  #  Create interview YEAR from v008 (replace v007 usage)
  
  dt[, int_year := cmc_year(v008)]
  dt[, int_month := cmc_month(v008)]   # optional
  
  sort(unique(dt$int_year))
  # ##  convert country specific  clender years to AD
  
  ##if the data collected on consecutive years for same country int_year ==first year of consecutive years
  
  dt <- dt %>% group_by(country, file) %>% mutate(
    y_min = min(int_year, na.rm = TRUE),
    y_max = max(int_year, na.rm = TRUE),
    consecutive = (n_distinct(int_year) <= 2) & (y_max - y_min == 1),
    int_year = if_else(consecutive, y_min, int_year) ) %>%
    ungroup() %>%select(-y_min, -y_max, -consecutive)
  
  dt <- dt %>%  mutate(int_year = case_when(country == "Nepal" & int_year>2050 ~ int_year - 56L, TRUE ~ int_year ))
  dt$int_year[dt$int_year==1952 & dt$country=="Nepal"]<-1996
  dt$int_year[ dt$country=="Afghanistan"]<-2015
  
}


# dt1 <- dt %>%
#   filter(v201 >= 1) %>%mutate(completed_fertility =
#       v623 == 5 |                       # infecund (fecundity status)
#       v226 == 994 |                     # menopausal (time since last period)
#       v215 == 994 |                     # hysterectomy / menopause proxy
#       v602 %in% c(3, 5) |               # wants no more OR infecund
#       v376 %in% c(23, 24) ) %>%  filter(completed_fertility)              # menopausal/hysterectomy OR infecund



## what if I only chose those who do not want to have more children 

# dt1<-dt%>%filter(v012>=40)

## if I only include women who probably stopped childbearing because of age (like filter above 40)
# dt1<-dt%>%filter(v012>=40 & v623!=5) #filter out infecund women and include all women of age 40+

##all women age 40+ and who do not want to have further children (challenge if include only 40+ do not include recent changes in younger cohort)


##2.Plot Mean age at last birth by edu  and Region -----------------------------------------

sort(unique(dt$RegionName))




dt1 <- dt %>% filter(v012 >= 40) %>%mutate(
  cohort = floor((int_year - v012)/5)*5)%>%mutate(cohort = paste0(cohort, "-", cohort + 4), rep_span = alb - afb)

colnames(dt1)

dt1 <- dt1 %>% filter(is.finite(alb), !is.na(int_year), !is.na(country))
dt1<-dt1%>%select(country,int_year,v012,v602,alb,afb,wt,v106,v201,cohort,rep_span,cluster,strata, RegionName)
dt1<-dt1%>%mutate(parity=as.factor(ifelse(v201>3, "4+",v201)))



dt1_plot <- dt1 %>%
  mutate(edu = factor(v106, levels = c(0,1,2,3), labels = c("No education","Primary","Secondary or above","Secondary or above"))) %>%
  mutate(cohort_start = as.integer(str_extract(cohort, "^[0-9]{4}"))) %>%
  mutate(cohort = factor(cohort, levels = unique(cohort[order(cohort_start)])))

##Regional pattern in MALB by edu---------------------------------------------------


alb_by_cohort_edu_ci <- dt1_plot %>%
  filter(!is.na(alb), !is.na(wt), wt > 0, !is.na(edu), !is.na(cohort)) %>%
  group_by(cohort, edu,RegionName) %>%
  summarise(
    mean_alb = weighted.mean(alb, w = wt, na.rm = TRUE),
    var_alb  = stats::weighted.mean((alb - mean_alb)^2, w = wt, na.rm = TRUE),
    n = n(),
    se = sqrt(var_alb / n),
    lo = mean_alb - 1.96*se,
    hi = mean_alb + 1.96*se,
    .groups = "drop"
  )



alb_by_cohort_edu_ci$RegionName <- factor(alb_by_cohort_edu_ci$RegionName,
  levels = c("Sub-Saharan Africa","Latin America & Caribbean","South & Southeast Asia"))

cb_pal <- c("No education"= "red3", "Primary"= "orange3","Secondary or above"= "#0072B2")

ggplot(alb_by_cohort_edu_ci %>% 
         filter(RegionName %in% c("Sub-Saharan Africa", "South & Southeast Asia", "Latin America & Caribbean")),
       aes(x = cohort, y = mean_alb, group = edu)) +
  geom_ribbon(aes(ymin = lo, ymax = hi, fill = edu), alpha = 0.18, colour = NA) +
  geom_line(aes(colour = edu), linewidth = 1.2) +
  geom_point(aes(colour = edu, shape = edu), size = 2.5, stroke = 0.9) +
  facet_wrap(~RegionName) +
  scale_colour_manual(values = cb_pal) +
  scale_fill_manual(values = cb_pal) +
  scale_shape_manual(values = c("No education" = 16, "Primary" = 17, "Secondary or above" = 15)) +
  labs(x = "Birth cohort of women", y = "Mean age at last birth", colour = "Education", fill = "Education", shape = "Education") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1,),legend.position = "top",axis.text = element_text(size=11,colour = "black"),
        text = element_text(size = 13, colour = "black"))


#National level pattern in MALB by edu---------------------------------------------------


alb_by_cohort_edu_ci <- dt1_plot %>%
  filter(!is.na(alb), !is.na(wt), wt > 0, !is.na(edu), !is.na(cohort)) %>%
  group_by(cohort, edu,country, RegionName) %>%
  summarise(
    mean_alb = weighted.mean(alb, w = wt, na.rm = TRUE),
    var_alb  = stats::weighted.mean((alb - mean_alb)^2, w = wt, na.rm = TRUE),
    n = n(),
    se = sqrt(var_alb / n),
    lo = mean_alb - 1.96*se,
    hi = mean_alb + 1.96*se,
    .groups = "drop" )



alb_by_cohort_edu_ci$RegionName <- factor(alb_by_cohort_edu_ci$RegionName,
                                          levels = c("Sub-Saharan Africa","Latin America & Caribbean","South & Southeast Asia"))

cb_pal <- c("No education"= "red3", "Primary"= "orange3","Secondary or above"= "#0072B2")

ggplot(alb_by_cohort_edu_ci %>% 
         filter(RegionName =="Sub-Saharan Africa"),
       aes(x = cohort, y = mean_alb, group = edu)) +
  geom_ribbon(aes(ymin = lo, ymax = hi, fill = edu), alpha = 0.18, colour = NA) +
  geom_line(aes(colour = edu), linewidth = 0.9) +
  geom_point(aes(colour = edu, shape = edu), size = 2.5, stroke = 0.9) +
  facet_wrap(~country) +
  scale_colour_manual(values = cb_pal) +
  scale_fill_manual(values = cb_pal) +
  scale_shape_manual(values = c("No education" = 16, "Primary" = 17, "Secondary or above" = 15)) +
  labs(x = "Birth cohort of women", y = "Mean age at last birth", colour = "Education", fill = "Education", shape = "Education") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1,),legend.position = "top",axis.text = element_text(size=11,colour = "black"),
        text = element_text(size = 13, colour = "black"))



check<-alb_by_cohort_edu_ci %>%filter(RegionName %in% c("Sub-Saharan Africa", "South & Southeast Asia", "Latin America & Caribbean"))
sort(unique((check$country)))           
