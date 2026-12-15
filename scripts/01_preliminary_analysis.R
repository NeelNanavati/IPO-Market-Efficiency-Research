
# ============================================================
# THE ECONOMICS OF IPO ACCESS
# India vs United States (2023-2025)
# Author: Neel Nanavati
# Stage 1: Data Preparation and Preliminary Analysis
# ============================================================


# 1. SET WORKING DIRECTORY

setwd("/Users/neelnanavati/Downloads/IPO Research ")

cat("Working directory:", getwd(), "\n")


# 2. VERIFY REQUIRED FILES

required_files <- c(
  "ipos.csv",
  "ipo-deals-2023-operating.csv",
  "ipo-deals-2024-operating.csv",
  "ipo-deals-2025-operating.csv"
)

missing_files <- required_files[!file.exists(required_files)]

if (length(missing_files) > 0) {
  stop(
    paste("Missing files:", paste(missing_files, collapse = ", "))
  )
}

cat("All required files found.\n")


# 3. IMPORT INDIAN DATA

india <- read.csv(
  "ipos.csv",
  stringsAsFactors = FALSE
)


# 4. IMPORT AND MERGE US DATA

usa2023 <- read.csv(
  "ipo-deals-2023-operating.csv",
  stringsAsFactors = FALSE
)

usa2024 <- read.csv(
  "ipo-deals-2024-operating.csv",
  stringsAsFactors = FALSE
)

usa2025 <- read.csv(
  "ipo-deals-2025-operating.csv",
  stringsAsFactors = FALSE
)

usa <- rbind(usa2023, usa2024, usa2025)

write.csv(
  usa,
  "USA_002_SkyIPO_Operating_2023_2025.csv",
  row.names = FALSE
)


# 5. FILTER RESEARCH PERIOD

india <- subset(
  india,
  listing_year %in% 2023:2025
)

usa <- subset(
  usa,
  substr(ipo_date, 1, 4) %in% as.character(2023:2025) &
    deal_type == "ipo"
)

cat("\nIndian IPOs:", nrow(india))
cat("\nUS IPOs:", nrow(usa), "\n")


# 6. CHECK DATA QUALITY

cat("\n--- DATA QUALITY ---\n")

cat("Duplicate Indian symbols:",
    sum(duplicated(india$symbol)), "\n")

cat("Duplicate US symbols:",
    sum(duplicated(usa$symbol)), "\n")

cat("Missing Indian listing returns:",
    sum(is.na(india$listing_day_close_gain_pct)), "\n")

cat("Missing US listing returns:",
    sum(is.na(usa$first_day_return)), "\n")


# 7. CALCULATE SECONDARY MARKET RETURNS

# Convert offer-price-based returns into returns
# measured from the first-day closing price.
# All returns are expressed in percentage points.

secondary_return <- function(total, initial) {
  ifelse(
    initial > -100,
    100 * ((1 + total / 100) /
             (1 + initial / 100) - 1),
    NA_real_
  )
}


# 8. STANDARDIZE INDIAN DATA

ind <- data.frame(
  country = "India",
  symbol = india$symbol,
  date = india$listing_date,
  offer_price = india$issue_price,
  day1 = india$listing_day_close_gain_pct,
  month1 = india$ret_1m_vs_listclose_pct,
  month3 = india$ret_3m_vs_listclose_pct,
  month6 = india$ret_6m_vs_listclose_pct,
  year1 = india$ret_1y_vs_listclose_pct
)


# 9. STANDARDIZE US DATA

us <- data.frame(
  country = "USA",
  symbol = usa$symbol,
  date = usa$ipo_date,
  offer_price = usa$offer_price,
  day1 = usa$first_day_return,
  
  month1 = secondary_return(
    usa$return_1m,
    usa$first_day_return
  ),
  
  month3 = secondary_return(
    usa$return_3m,
    usa$first_day_return
  ),
  
  month6 = secondary_return(
    usa$return_6m,
    usa$first_day_return
  ),
  
  year1 = secondary_return(
    usa$return_1y,
    usa$first_day_return
  )
)


# 10. COMBINE BOTH COUNTRIES

combined <- rbind(ind, us)

combined$year <- as.integer(
  substr(combined$date, 1, 4)
)

cat("\n--- IPO COUNTS BY COUNTRY AND YEAR ---\n")

print(table(combined$country, combined$year))

cat("\nTotal observations:", nrow(combined), "\n")


# 11. SUMMARY STATISTICS FUNCTION

summary_return <- function(x) {
  
  x <- x[is.finite(x)]
  
  if (length(x) == 0) {
    return(c(
      observations = 0,
      mean = NA_real_,
      median = NA_real_,
      sd = NA_real_,
      minimum = NA_real_,
      maximum = NA_real_,
      positive_pct = NA_real_
    ))
  }
  
  c(
    observations = length(x),
    mean = mean(x),
    median = median(x),
    sd = sd(x),
    minimum = min(x),
    maximum = max(x),
    positive_pct = 100 * mean(x > 0)
  )
}

return_columns <- c(
  "day1",
  "month1",
  "month3",
  "month6",
  "year1"
)


# 12. INDIAN SUMMARY STATISTICS

india_summary <- t(
  sapply(ind[return_columns], summary_return)
)

cat("\n--- INDIA: SUMMARY STATISTICS ---\n")

print(round(india_summary, 2))


# 13. US SUMMARY STATISTICS

usa_summary <- t(
  sapply(us[return_columns], summary_return)
)

cat("\n--- USA: SUMMARY STATISTICS ---\n")

print(round(usa_summary, 2))


# 14. US OFFER PRICE FILTER

# Preliminary robustness check based on
# Ritter's minimum offer price criterion of $5.
# The original US sample remains unchanged.

us_filtered <- subset(
  us,
  offer_price >= 5
)

usa_filtered_summary <- t(
  sapply(
    us_filtered[return_columns],
    summary_return
  )
)

cat("\n--- FILTERED US SAMPLE ---\n")

cat("US IPOs with offer price >= $5:",
    nrow(us_filtered), "\n")

print(round(usa_filtered_summary, 2))


# 15. IDENTIFY EXTREME RETURNS

# Flag extreme observations for investigation.
# Do not automatically delete them.

extreme_returns <- subset(
  combined,
  abs(day1) > 100
)

extreme_returns <- extreme_returns[
  order(
    extreme_returns$day1,
    decreasing = TRUE
  ),
]

cat("\n--- EXTREME FIRST-DAY RETURNS ---\n")

print(extreme_returns)


# 16. MISSING DATA ANALYSIS

cat("\n--- MISSING VALUES: INDIA ---\n")
print(colSums(is.na(ind)))

cat("\n--- MISSING VALUES: USA ---\n")
print(colSums(is.na(us)))


# 17. CREATE OUTPUT FOLDERS

dir.create("results", showWarnings = FALSE)
dir.create("graphs", showWarnings = FALSE)


# 18. VISUALIZATION: IPO ACTIVITY

png(
  "graphs/01_IPO_Activity.png",
  width = 1600,
  height = 1000,
  res = 150
)

barplot(
  table(combined$country, combined$year),
  beside = TRUE,
  col = c("darkorange", "steelblue"),
  main = "IPO Activity: India vs USA",
  xlab = "Year",
  ylab = "Number of IPOs",
  legend.text = TRUE,
  args.legend = list(x = "topleft", bty = "n")
)

dev.off()


# 19. VISUALIZATION: MEDIAN RETURNS

median_returns <- rbind(
  India = sapply(
    ind[return_columns],
    median,
    na.rm = TRUE
  ),
  
  USA = sapply(
    us[return_columns],
    median,
    na.rm = TRUE
  )
)

png(
  "graphs/02_Median_Returns.png",
  width = 1600,
  height = 1000,
  res = 150
)

barplot(
  median_returns,
  beside = TRUE,
  col = c("darkorange", "steelblue"),
  main = "Median IPO Returns: India vs USA",
  names.arg = c(
    "Listing Day",
    "1 Month",
    "3 Months",
    "6 Months",
    "1 Year"
  ),
  ylab = "Return (%)",
  legend.text = TRUE,
  args.legend = list(x = "topright", bty = "n")
)

abline(h = 0, col = "black")

dev.off()


# 20. VISUALIZATION: RETURN DISTRIBUTION

png(
  "graphs/03_First_Day_Distribution.png",
  width = 1600,
  height = 1000,
  res = 150
)

boxplot(
  day1 ~ country,
  data = combined,
  col = c("darkorange", "steelblue"),
  main = "Distribution of First-Day IPO Returns",
  ylab = "First-Day Return (%)",
  outline = FALSE
)

abline(h = 0, lty = 2)

dev.off()


# 21. VISUALIZATION: POSITIVE RETURNS

positive_returns <- rbind(
  India = india_summary[, "positive_pct"],
  USA = usa_summary[, "positive_pct"]
)

png(
  "graphs/04_Positive_Returns.png",
  width = 1600,
  height = 1000,
  res = 150
)

barplot(
  positive_returns,
  beside = TRUE,
  col = c("darkorange", "steelblue"),
  main = "Percentage of IPOs with Positive Returns",
  names.arg = c(
    "Listing Day",
    "1 Month",
    "3 Months",
    "6 Months",
    "1 Year"
  ),
  ylab = "Positive Returns (%)",
  ylim = c(0, 100),
  legend.text = TRUE
)

abline(h = 50, lty = 2)

dev.off()


# 22. EXPORT RESULTS

write.csv(
  combined,
  "results/IPO_preliminary_comparison.csv",
  row.names = FALSE
)

write.csv(
  india_summary,
  "results/India_summary_statistics.csv"
)

write.csv(
  usa_summary,
  "results/USA_summary_statistics.csv"
)

write.csv(
  usa_filtered_summary,
  "results/USA_filtered_summary_statistics.csv"
)

write.csv(
  extreme_returns,
  "results/IPO_extreme_returns_review.csv",
  row.names = FALSE
)

write.csv(
  median_returns,
  "results/Median_returns_comparison.csv"
)

write.csv(
  positive_returns,
  "results/Positive_returns_comparison.csv"
)


# 23. FINAL CONFIRMATION

cat("\n========================================")
cat("\nSTAGE 1 COMPLETED SUCCESSFULLY")
cat("\n========================================")

cat("\nIndian IPOs:", nrow(ind))
cat("\nUS IPOs:", nrow(us))
cat("\nCombined observations:", nrow(combined))
cat("\nFiltered US IPOs:", nrow(us_filtered))
cat("\nExtreme returns flagged:", nrow(extreme_returns))

cat("\n\nResults saved in:", file.path(getwd(), "results"))
cat("\nGraphs saved in:", file.path(getwd(), "graphs"))

cat("\n========================================\n")
