## Here we will study age at last birth in  South Asian countries from DHS data 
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
 
 
 ##2.Select region and country-----------------------------------------
 
 sort(unique(dt$RegionName))

 
 reg="South & Southeast Asia"
 
 
 dt1 <- dt %>% filter(v012 >= 40, RegionName == reg) %>%mutate(
     cohort = floor((int_year - v012)/5)*5)%>%mutate(cohort = paste0(cohort, "-", cohort + 4), rep_span = alb - afb)
 
 colnames(dt1)
 
 dt1 <- dt1 %>% filter(is.finite(alb), !is.na(int_year), !is.na(country))
 dt1<-dt1%>%select(country,int_year,v012,v602,alb,afb,wt,v106,v201,cohort,rep_span,cluster,strata)
dt1<-dt1%>%mutate(parity=as.factor(ifelse(v201>3, "4+",v201)))
#3. Plot--------------------------
###3.1 ALB distribution---------------------------------------
 
 pdf(paste0("Graph/alb_density_", reg, ".pdf"), width = 8, height = 6)
 
 for (cnt in unique(dt1$country)) {
   p <- ggplot(subset(dt1, country == cnt), aes(x = alb)) +
     geom_density(fill = "blue", alpha = 0.4) +
     facet_wrap(~ int_year) +
     labs(
       x = "Age at last birth",
       y = "Proportion of women",
       title = paste("Distribution of age at last birth (40+),", cnt) ) +
     theme_minimal() +
     geom_vline(xintercept = c(20, 30),
                linetype = "dashed", colour = "black")
   
   print(p)   
 }
 
 dev.off()


 
 ###3.2AFB distribution--------------------------------------------
 
 
 pdf(paste0("Graph/afb_density_", reg, ".pdf"), width = 8, height = 6)
 
 for (cnt in unique(dt1$country)) {
   p <- ggplot(subset(dt1, country == cnt), aes(x = afb)) +
     geom_density(fill = "blue", alpha = 0.4) +
     facet_wrap(~ int_year) +
     labs(
       x = "Age at frst birth",
       y = "Proportion of women",
       title = paste("Distribution of age at first birth (40+),", cnt) ) +
     theme_minimal() +
     geom_vline(xintercept = c(20, 30),
                linetype = "dashed", colour = "black")
   
   print(p)   
 }
 
 dev.off()
 

 
 
 ###3.3ALB percentile--------------------------------------------------------------
 
 pdf(paste0("Graph/alb_percentiles_", reg, ".pdf"), width = 8, height = 6)
 
 for (cnt in unique(dt1$country)) {
   
   d_pct <- dt1 %>%
     filter(country == cnt, !is.na(alb), !is.na(int_year)) %>%
     group_by(int_year) %>%
     summarise(
       p25 = quantile(alb, 0.25, na.rm = TRUE),
       p50 = quantile(alb, 0.50, na.rm = TRUE),
       p90 = quantile(alb, 0.90, na.rm = TRUE),
       .groups = "drop" ) %>%pivot_longer(cols = c(p25, p50, p90),names_to = "percentile",values_to = "value")
   
   p <- ggplot(d_pct, aes(x = int_year, y = value, linetype = percentile, group = percentile)) +
     geom_line() +
     geom_point() +
     labs(x = "Interview year",
       y = "Age at last birth",
       linetype = "Percentile",
       title = paste("Age at last birth by percentile,", cnt)) +
     theme_minimal()
   
   print(p)
 }

 dev.off()



 
## add education to the study---------------------------
with(dt1,table(v106))
dt1 %>% count(v106, sort = TRUE)

##ALB by education, 40+

dt2 <- dt1 %>%filter(v106<4)%>%
  mutate( v106 = recode(as.character(v106), "0" = "no education","1" = "primary", "2" = "secondary & above","3" = "secondary & above") )

edu_cols<-c("black","orange", "#009E73" )

pdf(paste0("Graph/edu_alb_density_", reg, ".pdf"), width = 10, height = 6)

for (cnt in sort(unique(dt1$country))) {

p <-ggplot(dt2%>%filter(country==cnt), aes(x = alb, colour = v106)) +
  geom_density(linewidth = 1, adjust = 1.2) +
  facet_wrap(~ cohort) +
  scale_colour_manual(values = c(
    "no education" = "black",  
    "primary"      = "orange",  
    "secondary & above"       = "#009E73" )) +
  labs( x = "Age at last birth (years)",
    y = "Proportion of women",
    colour = "Education",
    title=cnt,
    subtitle = "Distribution of ALB by education among women aged 40+ faceted by different birth cohort of women" ) +
  theme_minimal() + theme(axis.text = element_text(size=13), strip.text = element_text(size=13), legend.position = "bottom")+
  geom_vline(xintercept = c(20, 30), linetype = "dashed", colour = "black")

print(p)
}

dev.off()
## AFB by education, 40+

dt2 <- dt1 %>%filter(v106<4)%>%
  mutate( v106 = recode(as.character(v106), "0" = "no education","1" = "primary", "2" = "secondary & above","3" = "secondary & above") )

edu-cols<-c("black","orange", "#009E73" )

pdf(paste0("Graph/edu_afb_density_", reg, ".pdf"), width = 10, height = 6)

for (cnt in sort(unique(dt1$country))) {
  
  p <-ggplot(dt2%>%filter(country==cnt), aes(x = afb, colour = v106)) +
    geom_density(linewidth = 1, adjust = 1.2) +
    facet_wrap(~ cohort) +
    scale_colour_manual(values = c(
      "no education" = "black",  
      "primary"      = "orange",  
      "secondary & above"       = "#009E73" )) +
    labs( x = "Age at first birth (years)",
          y = "Proportion of women",
          colour = "Education",
          title=cnt,
          subtitle = "Distribution of AFB by education among women aged 40+ faceted by different birth cohort of women" ) +
    theme_minimal() + theme(axis.text = element_text(size=13), strip.text = element_text(size=13), legend.position = "bottom")+
    geom_vline(xintercept = c(20, 30), linetype = "dashed", colour = "black")
  
  print(p)
}

dev.off()



## addparity to the study---------------------------
with(dt1,table(parity))

##ALB by education, 40+

dt2 <- dt1 %>%mutate( parity = recode(as.factor(parity),"1" = "parity 1","2" = "parity 2", "3" = "parity 3","4" = "parity 4+"))

parity_cols <- c("#0072B2","#E69F00","#009E73","red4" )


pdf(paste0("Graph/parity_alb_density_", reg, ".pdf"), width = 10, height = 6)

for (cnt in sort(unique(dt1$country))) {
  
  p <-ggplot(dt2, aes(x = alb, colour = parity)) +
    geom_density(linewidth = 1, adjust = 1.2) +
    facet_wrap(~ cohort) +
    scale_colour_manual(values = parity_cols) +
    labs( x = "Age at last birth (years)",
          y = "Proportion of women",
          colour = "parity",
          title=cnt,
          subtitle = "Distribution of ALB by parity among women aged 40+ faceted by different birth cohort of women" ) +
    theme_minimal() + theme(axis.text = element_text(size=13), strip.text = element_text(size=13), legend.position = "bottom")+
    geom_vline(xintercept = c(20, 30), linetype = "dashed", colour = "black")
  
  print(p)
}

dev.off()






##ALB by education and parity
dt2 <- dt1 %>%filter(v106<4)%>%
  mutate( v106 = recode(as.factor(v106), "0" = "no education","1" = "primary", "2" = "secondary & above","3" = "secondary & above") )

dt2 <- dt2 %>%mutate( parity = recode(as.factor(parity),"1" = "parity 1","2" = "parity 2", "3" = "parity 3","4" = "parity 4+"))

edu_cols<-c("black","orange", "#009E73")


pdf(paste0("Graph/edu_parity_alb_density_", reg, ".pdf"), width = 10, height = 6)

for (cnt in sort(unique(dt1$country))) {
  
  p <-ggplot(dt2%>%filter(cohort%in%c("1935-1939", "1960-1964", "1980-1984")), aes(x = alb, colour = v106,group=v106)) +
    geom_density(linewidth = 1, adjust = 1.2) +
    facet_grid(parity~ cohort) +
    scale_colour_manual(values = c(
      "no education" = "black",  
      "primary"      = "orange",  
      "secondary & above"  = "#009E73" )) +
    labs( x = "Age at last birth (years)",
          y = "Proportion of women",
          colour = "Education",
          title=cnt,
          subtitle = "Distribution of ALB by edu-parity among women aged 40+ faceted by different birth cohort of women" ) +
    theme_minimal() + theme(axis.text = element_text(size=13), strip.text = element_text(size=13), legend.position = "bottom")+
    geom_vline(xintercept = c(20, 30), linetype = "dashed", colour = "black")
  
  
  print(p)
}

dev.off()



##3.5 Decompose by education------------------------
# install.packages("DemoDecomp")
library(DemoDecomp)

dt2 <- dt1 %>%filter(v106<4)%>%
  mutate( v106 = recode(as.character(v106), "0" = "no education","1" = "primary", "2" = "secondary & above","3" = "secondary & above") )%>%
  mutate(edu=v106)


# 1) Prepare cohort order 
# Split "1965-1969" into start/end years; use start year to sort cohorts
dt2 <- dt2 %>%
  separate(cohort, into = c("cohortst", "cohortnd"), sep = "-", remove = FALSE, convert = TRUE)

# 2) Build cohort x education summaries (weighted mean + weighted share)

agg <- dt2 %>%
  filter(!is.na(alb), !is.na(wt), !is.na(country), !is.na(cohort), !is.na(edu)) %>%
  group_by(country, cohort, cohortst, edu) %>%
  summarise( w = sum(wt),mean_alb = weighted.mean(alb, wt),.groups = "drop" ) %>%
  group_by(country) %>%
  complete(cohort, edu, fill = list(w = 0, mean_alb = NA_real_)) %>%
  separate(cohort, into = c("cohortst", "cohortnd"), sep = "-", remove = FALSE, convert = TRUE) %>%
  group_by(country, cohort) %>%mutate( prop = ifelse(sum(w) > 0, w / sum(w), 0)) %>% ungroup()
# missing edu group => contributes 0


# 3) Consecutive-cohort Kitagawa decomposition within each country
result <- agg %>% arrange(country, cohortst, edu) %>%group_by(country, edu)%>%
  mutate(cohort_prev= lag(cohort),prop_prev= lag(prop), mean_prev= lag(mean_alb))%>%
  ungroup() %>%filter(!is.na(cohort_prev)) %>%
  mutate(comp_i = (prop - prop_prev) * (mean_alb + mean_prev) / 2,
 rate_i = (mean_alb - mean_prev) * (prop + prop_prev) / 2)%>%
  group_by(country, cohort_prev, cohort) %>%
  summarise(comp  = sum(comp_i), rate  = sum(rate_i),total = comp + rate,.groups = "drop") %>%
  mutate(transition = paste0(cohort_prev, " → ", cohort))


fmt_transition <- function(x){
  a <- str_extract(x, "^\\d{4}")
  b <- str_extract(x, "(?<=→\\s)\\d{4}")
  paste0(a, "–", b)
}


# Education-specific Kitagawa components (one row per edu)
result_by_edu <- agg %>%arrange(country, cohortst, edu) %>%group_by(country, edu) %>%
  mutate(cohort_prev = lag(cohort),prop_prev  = lag(prop),mean_prev   = lag(mean_alb) ) %>%
  ungroup() %>% filter(!is.na(cohort_prev))%>%mutate(
    comp = (prop - prop_prev) * (mean_alb + mean_prev) / 2,
    rate = (mean_alb - mean_prev) * (prop + prop_prev) / 2,
    transition = paste0(cohort_prev, " → ", cohort),
    trans_lab  = fmt_transition(transition)) %>%select(country, trans_lab, edu, comp, rate)

# Totals per transition (for dashed "Total" line)
result_total <- result_by_edu %>%group_by(country, trans_lab) %>%
  summarise( comp = sum(comp), rate = sum(rate),total = comp + rate, .groups = "drop")



pdf("Graph/decomp_alb_edu.pdf", width = 11, height = 6, onefile = TRUE)

for (ctry in sort(unique(result_by_edu$country))) {
  
  pdat <- result_by_edu %>%
    filter(country == ctry) %>%
    mutate(trans_lab = factor(trans_lab, levels = unique(trans_lab))) %>%
    pivot_longer(c(comp, rate), names_to = "composition", values_to = "value") %>%
    mutate(
      edu = as.character(edu),
      composition = ifelse(composition == "comp", "composition", "rate"),
      fill_grp = paste0(edu, " | ", composition)
    )
  
  # base colors by education (must match your actual edu labels)
  base_cols <- c(
    "no education" = "#E64B35",
    "primary" = "#00A087",
    "secondary & above" = "#3C5488"
  )
  
  # build fill colors dynamically from what exists in pdat
  fill_cols <- setNames(
    object = sapply(unique(pdat$fill_grp), function(k){
      e <- str_trim(str_split(k, "\\|")[[1]][1])
      comp <- str_trim(str_split(k, "\\|")[[1]][2])
      col <- base_cols[e]
      if (is.na(col)) "#999999" else if (comp == "rate") alpha(col, 0.35) else col
    }),
    nm = unique(pdat$fill_grp)
  )
  
  ptot <- result_total %>%
    filter(country == ctry) %>%
    mutate(trans_lab = factor(trans_lab, levels = levels(pdat$trans_lab)))
  
  p <- ggplot(pdat, aes(x = trans_lab, y = value, fill = fill_grp)) +
    geom_hline(yintercept = 0) +
    geom_col() +
    geom_segment(
      data = ptot,
      aes(x = as.numeric(trans_lab) - 0.45,
          xend = as.numeric(trans_lab) + 0.45,
          y = total, yend = total,
          linetype = "Total"),
      inherit.aes = FALSE,
      linewidth = 0.8
    ) +
    scale_fill_manual(values = fill_cols, name = "Education | Composition") +
    scale_linetype_manual(values = c(Total = "dashed"), name = "") +
    labs(
      title = paste0(ctry, ": Decomposition"),
      x = "Cohort change",
      y = "Change in mean ALB (years)"
    ) +
    theme_bw() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "bottom")
  
  print(p)
}

dev.off()


## Mean ALB by edu and total 

 library(survey); library(srvyr)
options(survey.lonely.psu="adjust")

des <- dt2 %>% as_survey_design(ids=cluster, strata=strata, weights=wt, nest=TRUE)  # change v021/v022 if needed

alb_edu_ci <- des %>% group_by(country, cohort, cohortst, edu) %>% summarise(mean_alb=survey_mean(alb, vartype="ci", level=.95)) %>%
  rename(lwr=mean_alb_low, upr=mean_alb_upp)

alb_tot_ci <- des %>% group_by(country, cohort, cohortst) %>% summarise(mean_alb=survey_mean(alb, vartype="ci", level=.95)) %>%
  rename(lwr=mean_alb_low, upr=mean_alb_upp) %>% mutate(edu="Total")

plot_dat <- bind_rows(alb_edu_ci, alb_tot_ci) %>% arrange(country, cohortst)


# --- PLOT (one country per page; ribbons = 95% CI) ---
pdf("Graph/mean_ALB_by_edu_total_withCI.pdf", width=10, height=6, onefile=TRUE)
for (ctry in sort(unique(plot_dat$country))) {
  pdat <- plot_dat %>% filter(country==ctry) %>% mutate(cohort=factor(cohort, levels=unique(cohort[order(cohortst)])))
  p <- ggplot(pdat, aes(cohort, mean_alb, group=edu, colour=edu)) +
    geom_ribbon(aes(ymin=lwr, ymax=upr, fill=edu), alpha=.15, colour=NA) +
    geom_line(linewidth=1) + geom_point(size=2) +
    scale_colour_manual(values=c("no education"="#E64B35","primary"="#00A087","secondary & above"="#3C5488","Total"="black")) +
    scale_fill_manual(values=c("no education"="#E64B35","primary"="#00A087","secondary & above"="#3C5488","Total"="black")) +
    labs(title=paste0(ctry,": Mean ALB by education (95% CI)"), x="Birth cohort", y="Mean age at last birth (years)", colour=NULL, fill=NULL) +
    theme_bw() + theme(axis.text.x=element_text(angle=45,hjust=1), legend.position="bottom")
  print(p)
}
dev.off()
