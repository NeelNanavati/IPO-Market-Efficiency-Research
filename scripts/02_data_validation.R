
# ============================================================
# THE ECONOMICS OF IPO ACCESS
# Author: Neel Nanavati
# Stage 2: Data Validation and Sensitivity Analysis
# ============================================================

setwd("/Users/neelnanavati/Downloads/IPO Research ")

dir.create("validation", showWarnings = FALSE)

# 1. IMPORT DATA

ipo <- read.csv(
  "results/IPO_preliminary_comparison.csv"
)

india_raw <- read.csv("ipos.csv")

usa_raw <- read.csv(
  "USA_002_SkyIPO_Operating_2023_2025.csv"
)

ipo$date <- as.Date(ipo$date)

returns <- c("day1", "month1", "month3",
             "month6", "year1")

# 2. BASIC VALIDATION

cat("\n--- BASIC VALIDATION ---\n")

print(dim(ipo))

print(table(ipo$country, ipo$year))

cat("\nDuplicate country-symbol combinations:\n")

print(sum(duplicated(ipo[c("country", "symbol")])))

cat("\nInvalid offer prices:\n")

print(subset(ipo, offer_price <= 0))

cat("\nInvalid dates:\n")

print(sum(is.na(ipo$date)))


# 3. MISSING DATA BY COUNTRY AND YEAR

missing_report <- aggregate(
  ipo[returns],
  by = list(country = ipo$country,
            year = ipo$year),
  FUN = function(x) sum(!is.finite(x))
)

cat("\n--- MISSING DATA ---\n")

print(missing_report)

write.csv(
  missing_report,
  "validation/01_missing_data.csv",
  row.names = FALSE
)


# 4. FLAG SUSPICIOUS RETURNS

ipo$flag_extreme <- !is.na(ipo$day1) &
  abs(ipo$day1) > 100

ipo$flag_near_total_loss <- !is.na(ipo$day1) &
  ipo$day1 <= -99

ipo$flag_invalid_return <- apply(
  ipo[returns], 1,
  function(x) any(x < -100, na.rm = TRUE)
)

ipo$flag_missing_day1 <- !is.finite(ipo$day1)

ipo$flag_low_us_price <- ipo$country == "USA" &
  ipo$offer_price < 5

ipo$flag_review <- with(
  ipo,
  flag_extreme |
    flag_near_total_loss |
    flag_invalid_return |
    flag_missing_day1
)

review <- subset(ipo, flag_review)

write.csv(
  review,
  "validation/02_flagged_IPOs.csv",
  row.names = FALSE
)

cat("\n--- FLAGGED OBSERVATIONS ---\n")

print(colSums(ipo[grep("^flag_", names(ipo))]))


# 5. CHECK RETURN HORIZONS

# Use the research date as an upper bound.
# Actual source extraction dates must still be verified.

as_of <- as.Date("2026-12-14")

ipo$age_days <- as.numeric(as_of - ipo$date)

ipo$flag_early_year1 <- !is.na(ipo$year1) &
  ipo$age_days < 365

cat("\n--- PREMATURE ONE-YEAR RETURNS ---\n")

print(subset(ipo, flag_early_year1))

write.csv(
  subset(ipo, flag_early_year1),
  "validation/03_horizon_review.csv",
  row.names = FALSE
)


# 6. INSPECT ORIGINAL US VARIABLES

cat("\n--- US SOURCE VARIABLES ---\n")

print(names(usa_raw))

audit_symbols <- c(
  "AIRE", "TOPW", "NMAX", "APGE",
  "UCAR", "FIG", "CRCL"
)

usa_audit <- subset(
  usa_raw,
  symbol %in% audit_symbols
)

print(usa_audit)

write.csv(
  usa_audit,
  "validation/04_US_source_review.csv",
  row.names = FALSE
)


# 7. VERIFY INDIAN FIRST-DAY RETURN FORMULA

india_raw <- subset(
  india_raw,
  listing_year %in% 2023:2025
)

india_raw$recalculated_day1 <- with(
  india_raw,
  100 * (list_close / issue_price - 1)
)

india_raw$return_difference <-
  india_raw$recalculated_day1 -
  india_raw$listing_day_close_gain_pct

india_mismatch <- subset(
  india_raw,
  abs(return_difference) > 0.01
)

cat("\n--- INDIAN RETURN MISMATCHES ---\n")

print(nrow(india_mismatch))

write.csv(
  india_mismatch,
  "validation/05_India_return_mismatches.csv",
  row.names = FALSE
)


# 8. DEFINE SENSITIVITY SAMPLES

# No observations are permanently deleted.

india <- subset(ipo, country == "India")

usa <- subset(ipo, country == "USA")

usa_5 <- subset(usa, offer_price >= 5)

india_no_extreme <- subset(
  india, abs(day1) <= 100
)

usa_no_extreme <- subset(
  usa, abs(day1) <= 100
)

usa_5_no_extreme <- subset(
  usa_5, abs(day1) <= 100
)


# 9. WINSORIZATION FUNCTION

# Cap returns at the 1st and 99th percentiles.
# Used only as a sensitivity check.

winsorize <- function(x) {
  
  valid <- is.finite(x)
  
  if (sum(valid) < 2) return(x)
  
  limits <- quantile(
    x[valid],
    probs = c(0.01, 0.99)
  )
  
  x[valid] <- pmax(
    limits[1],
    pmin(x[valid], limits[2])
  )
  
  x
}


# 10. SUMMARY FUNCTION

summarize <- function(x) {
  
  x <- x[is.finite(x)]
  
  if (length(x) == 0) {
    return(c(
      n = 0, mean = NA, median = NA,
      sd = NA, positive_pct = NA
    ))
  }
  
  c(
    n = length(x),
    mean = mean(x),
    median = median(x),
    sd = sd(x),
    positive_pct = 100 * mean(x > 0)
  )
}


# 11. FIRST-DAY SENSITIVITY ANALYSIS

sensitivity <- rbind(
  
  India_raw =
    summarize(india$day1),
  
  USA_raw =
    summarize(usa$day1),
  
  USA_price_5 =
    summarize(usa_5$day1),
  
  India_no_extreme =
    summarize(india_no_extreme$day1),
  
  USA_no_extreme =
    summarize(usa_no_extreme$day1),
  
  USA_price_5_no_extreme =
    summarize(usa_5_no_extreme$day1),
  
  India_winsorized =
    summarize(winsorize(india$day1)),
  
  USA_winsorized =
    summarize(winsorize(usa$day1)),
  
  USA_price_5_winsorized =
    summarize(winsorize(usa_5$day1))
)

cat("\n--- SENSITIVITY ANALYSIS ---\n")

print(round(sensitivity, 2))

write.csv(
  sensitivity,
  "validation/06_sensitivity_analysis.csv"
)


# 12. YEAR-BY-YEAR COMPARISON

yearly_results <- do.call(
  rbind,
  lapply(2023:2025, function(y) {
    
    do.call(rbind, lapply(
      c("India", "USA"), function(ct) {
        
        d <- subset(
          ipo, year == y & country == ct
        )
        
        data.frame(
          year = y,
          country = ct,
          t(summarize(d$day1))
        )
      }
    ))
  })
)

cat("\n--- YEARLY RESULTS ---\n")

print(yearly_results)

write.csv(
  yearly_results,
  "validation/07_yearly_results.csv",
  row.names = FALSE
)


# 13. MATCHED ONE-YEAR SAMPLE

# Compare first-day and one-year returns
# using the same companies within each country.
# US return definitions remain provisional.

matched <- subset(
  ipo,
  is.finite(day1) &
    is.finite(year1) &
    age_days >= 365
)

matched_results <- do.call(
  rbind,
  lapply(c("India", "USA"), function(ct) {
    
    d <- subset(matched, country == ct)
    
    rbind(
      data.frame(
        country = ct,
        period = "First day",
        t(summarize(d$day1))
      ),
      
      data.frame(
        country = ct,
        period = "One year aftermarket",
        t(summarize(d$year1))
      )
    )
  })
)

cat("\n--- MATCHED SAMPLE ---\n")

print(matched_results)

write.csv(
  matched_results,
  "validation/08_matched_sample.csv",
  row.names = FALSE
)


# 14. SENSITIVITY GRAPH

png(
  "validation/09_sensitivity_graph.png",
  width = 1800,
  height = 1200,
  res = 150
)

par(mar = c(5, 13, 4, 2))

barplot(
  rev(sensitivity[, "mean"]),
  names.arg = rev(
    gsub("_", " ", rownames(sensitivity))
  ),
  horiz = TRUE,
  las = 1,
  col = "steelblue",
  main = "Sensitivity of Mean First-Day Returns",
  xlab = "Mean Return (%)"
)

abline(v = 0, lty = 2)

dev.off()


# 15. EXPORT FLAGGED MASTER DATASET

write.csv(
  ipo,
  "validation/10_IPO_master_flagged.csv",
  row.names = FALSE
)

cat("\n====================================")
cat("\nSTAGE 2 DIAGNOSTICS COMPLETED")
cat("\nOriginal observations:", nrow(ipo))
cat("\nObservations flagged:", nrow(review))
cat("\nNo observations permanently removed.")
cat("\n====================================\n")
