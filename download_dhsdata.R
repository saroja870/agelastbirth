
### PROJECT: Age at last birth

### DOWNLOADING DHS BR DATA FROM WEBSITE


rm(list=ls())
library(rdhs); library(dplyr); library(purrr); library(readr); library(stringr)

# ## login password DOB
set_rdhs_config(email="sarojaadhikari2@gmail.com",
                project="Global population projections",
                cache_path="Data", config_path="rdhs.json",
                global=FALSE, timeout=240)

out_dir <- "Data/dhs_br_files"
dir.create(out_dir, recursive=TRUE, showWarnings=FALSE)



## =========================
## 1) DOWNLOAD BR DATASETS (DHS only)
## =========================
meta_br <- dhs_datasets(fileFormat="spss", fileType="BR") %>%
  transmute(FileName, SurveyType, CountryName, SurveyYear) %>%
  filter(SurveyType=="DHS")

walk(meta_br$FileName, ~get_datasets(.x, output_dir_root=out_dir, download_option="rds"))

## =========================
## 2) READ + KEEP VARIABLES
## =========================
br_files <- list.files(out_dir, pattern="\\.rds$", recursive=TRUE, full.names=TRUE)

keep_vars <- c(
  "CountryName","SurveyYear", "caseid","v000","v001","v021","v022","v023","v005","v007","v008","v011","v012",
  "v025","v106","v133","v201","v208","v218","v221","v602","v605","v613","v623","v226","v215","v213","v212","v218","v376",
  "b3","b4","b5","b9","bidx","bord"
)

br <- map_dfr(br_files, \(f){
  d <- haven::zap_labels(readRDS(f))
  tibble::as_tibble(d) %>% mutate(file = basename(f)) %>% select(any_of(c("file", keep_vars)))
})

## If CountryName/SurveyYear not present in file, derive from meta_br using filename prefix (optional)
## (Usually not needed; many recodes contain v000 or can be merged by file.)

## =========================
## 3) COMPUTE AFB + ALB FROM BR (ONE ROW PER WOMAN)
## =========================
library(data.table)

setDT(br)
br[, uid := paste0(file, "_", caseid)]

br <- br[!is.na(v008) & !is.na(v011)]

# --- Validate only v011 & v008 (and optionally v012 if present) ---
br[, cmc_ok := (v011 >= 1) & (v008 >= 1) & (v011 <= v008)]

if ("v012" %in% names(br)) {
  br[, cmc_ok := cmc_ok & !is.na(v012) & abs(((v008 - v011)/12) - v012) <= 1]
}

# --- b3 must be after mother DOB and before interview ---
br[, b3_ok := cmc_ok & !is.na(b3) & (b3 >= 1) & (b3 > v011) & (b3 <= v008)]

# helper: interview year from v008 (CMC)
cmc_year <- function(cmc) 1900L + (cmc - 1L) %/% 12L



# Keep only valid births, 1 row per birth
births <- br[b3_ok == TRUE, .(
  uid,
  file    = file,
  country = substr(file, 1, 2),
  wt      = v005 / 1e6,
  cluster = fifelse(!is.na(v021), v021, v001),
  strata  = fifelse(!is.na(v022), v022, v023),
  
  v008 = v008,
  v011 = v011,
  v012 = v012,
  int_year = cmc_year(v008),
  
  v025 = v025, v106 = v106, v133 = v133,
  
  # birth-level vars
  b3   = b3,
  bord = bord,
  bidx = bidx,
  b4   = b4,     # sex
  b5   = b5,     # alive
  b9   = b9      # age at death (if dead)
)]

# Age at this birth (mother's age)
births[, age_at_birth := (b3 - v011) / 12]


## 3C) PARITY AT EACH AGE (FOR SEQUENCES)
## =========================
ages <- 12:49

# Prepare birth ages (integer ages is easiest for yearly sequences)
births[, age_birth_int := floor(age_at_birth)]  # or round(), but floor is standard

# Count births by woman and age
birth_counts <- births[, .N, by = .(uid, age_birth_int)]
setnames(birth_counts, "N", "n_births_at_age")

# Create a full age grid for all women
women_ids <- unique(br[cmc_ok == TRUE, uid])
grid <- CJ(uid = women_ids, age = ages)

# Merge counts and cumulate
grid <- merge(grid, birth_counts, by.x = c("uid","age"), by.y = c("uid","age_birth_int"), all.x = TRUE)
grid[is.na(n_births_at_age), n_births_at_age := 0L]
setorder(grid, uid, age)
grid[, parity := cumsum(n_births_at_age), by = uid]
grid[, parity_state := fifelse(parity >= 4, "P4+", paste0("P", parity))]





## Now create women data 1 row per women

women <- br[cmc_ok == TRUE, .(
  file    = file[1],
  country = substr(file[1], 1, 2),
  wt      = v005[1] / 1e6,
  cluster = fifelse(!is.na(v021[1]), v021[1], v001[1]),
  strata  = fifelse(!is.na(v022[1]), v022[1], v023[1]),
  
  # take a stable value per woman (most common non-missing)
  v008 = as.integer(names(which.max(table(v008)))),
  v011 = as.integer(names(which.max(table(v011)))),
  v012 = if ("v012" %in% names(br)) as.integer(names(which.max(table(v012)))) else NA_integer_,
  
  int_year = cmc_year(as.integer(names(which.max(table(v008))))),
  
  v025 = v025[1], v106 = v106[1], v133 = v133[1],
  v201 = v201[1], v602 = v602[1], v605 = v605[1], v613 = v613[1],
  v623 = v623[1], v226 = v226[1], v215 = v215[1], v213 = v213[1], v212 = v212[1],
  v376 = v376[1],
  
  # CRITICAL FIX: first/last birth from VALID b3 only
  b3_first = if (any(b3_ok)) min(b3[b3_ok], na.rm = TRUE) else NA_integer_,
  b3_last  = if (any(b3_ok)) max(b3[b3_ok], na.rm = TRUE) else NA_integer_,
  n_births_valid = sum(b3_ok, na.rm = TRUE),
  n_births_total = .N), by = uid]

women[, `:=`( afb = (b3_first - v011) / 12,
  alb = (b3_last  - v011) / 12)]
## =========================
## 5) SAVE
## =========================
write_rds(women, "Data/br_updateddhs_jan2026.rds")
write_rds(births, "Data/br_births_long_march2026.rds")

write_rds(grid, "Data/br_births_sequence_march2026.rds")

sort(unique(substr(basename(br_files), 1, 2)))
sort(unique(women$country))

