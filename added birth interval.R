## ============================================================================
## ALB PROJECT — 00b. BUILD INTERVAL FILE FROM EXISTING JANUARY EXTRACT
## No re-download. Derives the birth-interval vector from the births-long file,
## builds per-woman interval summaries, merges onto the January woman file,
## and writes br_women_intervals_march2026.rds (input for 01_prepare_alb.R).
##
## INPUTS (adjust names if yours differ):
##   Data/br_updateddhs_jan2026.rds      woman-level (uid, afb, alb, covariates)
##   Data/br_births_long_march2026.rds   birth-level (uid, b3, ...)
## ============================================================================

rm(list = ls()); Sys.setenv(LANGUAGE = "en")
suppressPackageStartupMessages({ library(data.table); library(readr) })

women  <- readRDS("Data/br_updateddhs_jan2026.rds"); setDT(women)
births <- readRDS("Data/br_births_long_march2026.rds"); setDT(births)

stopifnot("uid" %in% names(women), all(c("uid","b3") %in% names(births)))

## ---- 1. Collapse twins to one dated birth EVENT per woman -----------------
##  (twins share a b3 -> would create spurious 0-month intervals)
events <- births[!is.na(b3), .(n_multiple = .N), by = .(uid, b3)]
setorder(events, uid, b3)
events[, seq := rowid(uid)]
events[, ibi := b3 - shift(b3), by = uid]   # months since previous birth event

## ---- 2. Per-woman interval summaries --------------------------------------
##  short <30m (spacing), medium 30-59m, long >=60m (postponement signal);
##  ibi_last = terminal interval (where stopping lives).
ivec <- events[!is.na(ibi) & ibi > 0, {
  n <- .N
  list(n_intervals = n,
       ibi_mean   = mean(ibi),
       ibi_median = as.numeric(median(ibi)),
       ibi_first  = ibi[1],
       ibi_last   = ibi[n],
       sh_short   = mean(ibi < 30),
       sh_medium  = mean(ibi >= 30 & ibi < 60),
       sh_long    = mean(ibi >= 60))
}, by = uid]

## ---- 3. Merge onto the January woman file ---------------------------------
w <- merge(women, ivec, by = "uid", all.x = TRUE)

## span if not already present
if (!"span" %in% names(w)) w[, span := alb - afb]

## ---- 4. Save (name matches what 01_prepare_alb.R reads) -------------------
saveRDS(w, "Data/br_women_intervals_march2026.rds")

## ---- 5. Sanity ------------------------------------------------------------
cat("women:", nrow(w),
    "| with >=2 births (has intervals):", sum(!is.na(w$ibi_mean)), "\n")
print(summary(w[!is.na(ibi_mean), .(afb, alb, span, ibi_mean, ibi_last, sh_long)]))
