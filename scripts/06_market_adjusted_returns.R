
# ============================================================
# THE ECONOMICS OF IPO ACCESS
# Author: Neel Nanavati
# Stage 6: Market-Adjusted IPO Performance
# India vs USA, 2023-2025
# ============================================================


# 1. WORKING DIRECTORY

possible_dirs <- path.expand(c(
  "~/Downloads/IPO Research ",
  "~/Downloads/IPO Research",
  getwd(),
  dirname(getwd())
))

valid_dirs <- possible_dirs[
  dir.exists(possible_dirs)
]

find_files <- function(pattern, directory) {
  
  list.files(
    directory,
    pattern = pattern,
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
}

root <- NULL

for (p in valid_dirs) {
  
  if (
    length(find_files(
      "^10_IPO_master_flagged\\.csv$", p
    )) > 0
  ) {
    
    root <- p
    break
  }
}

if (is.null(root)) {
  
  stop("IPO research directory not found.")
}

setwd(root)

dir.create(
  "market_adjusted",
  showWarnings = FALSE
)

set.seed(123)

cat("Working directory:", getwd(), "\n")


# 2. PACKAGES

packages <- c(
  "lubridate",
  "sandwich",
  "lmtest"
)

for (p in packages) {
  
  if (!requireNamespace(p, quietly = TRUE)) {
    
    install.packages(
      p,
      repos = "https://cloud.r-project.org"
    )
  }
}

library(lubridate)
library(sandwich)
library(lmtest)


# 3. LOCATE INPUT FILES

master_path <- find_files(
  "^10_IPO_master_flagged\\.csv$",
  root
)[1]

nifty_merged <- find_files(
  "^BMK_001_Nifty50_Daily_2023_2026\\.csv$",
  root
)

nifty_raw <- find_files(
  "^NIFTY.*Historical.*\\.csv$",
  root
)

sp500_path <- find_files(
  "^(SP500|BMK_002_SP500_Daily_2023_2026)\\.csv$",
  root
)

if (
  length(nifty_merged) == 0 &&
  length(nifty_raw) == 0
) {
  
  stop("Nifty 50 benchmark files not found.")
}

if (length(sp500_path) == 0) {
  
  stop("S&P 500 benchmark file not found.")
}

cat("Master dataset:", master_path, "\n")

cat("S&P 500:", sp500_path[1], "\n")


# 4. IMPORT IPO MASTER DATASET

ipo <- read.csv(
  master_path,
  stringsAsFactors = FALSE
)

required <- c(
  "country",
  "symbol",
  "date",
  "offer_price",
  "day1",
  "month1",
  "month3",
  "month6",
  "year1",
  "year"
)

stopifnot(
  all(required %in% names(ipo))
)

ipo$date <- as.Date(ipo$date)

numeric_vars <- c(
  "offer_price",
  "day1",
  "month1",
  "month3",
  "month6",
  "year1",
  "year"
)

for (v in numeric_vars) {
  
  ipo[[v]] <- suppressWarnings(
    as.numeric(
      as.character(ipo[[v]])
    )
  )
}

ipo <- subset(
  ipo,
  year %in% 2023:2025 &
    country %in% c("India", "USA") &
    !is.na(date)
)

ipo$year <- factor(ipo$year)

stopifnot(
  !anyDuplicated(
    paste(ipo$country, ipo$symbol)
  )
)

cat("Initial IPO sample:", nrow(ipo), "\n")

print(table(ipo$country, ipo$year))


# 5. IMPORT NIFTY 50

if (length(nifty_merged) > 0) {
  
  nifty <- read.csv(
    nifty_merged[1],
    stringsAsFactors = FALSE
  )
  
  nifty <- data.frame(
    date = as.Date(nifty$date),
    close = nifty$close
  )
  
} else {
  
  nifty <- do.call(
    rbind,
    lapply(nifty_raw, function(f) {
      
      x <- read.csv(
        f,
        stringsAsFactors = FALSE
      )
      
      names(x) <- tolower(
        trimws(names(x))
      )
      
      data.frame(
        
        date = as.Date(
          parse_date_time(
            x$date,
            orders = c(
              "d b Y",
              "dmy",
              "ymd"
            ),
            locale = "C"
          )
        ),
        
        close = x$close
      )
    })
  )
}


# 6. IMPORT S&P 500

sp500 <- read.csv(
  sp500_path[1],
  stringsAsFactors = FALSE
)

names(sp500) <- tolower(
  names(sp500)
)

date_column <- intersect(
  c("observation_date", "date"),
  names(sp500)
)[1]

close_column <- intersect(
  c("sp500", "close"),
  names(sp500)
)[1]

if (
  is.na(date_column) ||
  is.na(close_column)
) {
  
  stop("Unexpected S&P 500 column names.")
}

sp500 <- data.frame(
  date = as.Date(
    sp500[[date_column]]
  ),
  
  close = sp500[[close_column]]
)


# 7. CLEAN BENCHMARK DATA

clean_benchmark <- function(x) {
  
  x$close <- suppressWarnings(
    as.numeric(
      gsub(
        ",", "",
        as.character(x$close)
      )
    )
  )
  
  x <- subset(
    x,
    !is.na(date) &
      is.finite(close) &
      close > 0
  )
  
  x <- unique(x)
  
  x <- x[order(x$date), ]
  
  if (anyDuplicated(x$date)) {
    
    stop("Conflicting benchmark dates detected.")
  }
  
  if (nrow(x) == 0) {
    
    stop("Benchmark contains no valid observations.")
  }
  
  rownames(x) <- NULL
  
  x
}

nifty <- clean_benchmark(nifty)

sp500 <- clean_benchmark(sp500)

benchmarks <- list(
  India = nifty,
  USA = sp500
)

benchmark_summary <- do.call(
  rbind,
  lapply(names(benchmarks), function(c) {
    
    b <- benchmarks[[c]]
    
    data.frame(
      country = c,
      observations = nrow(b),
      start_date = min(b$date),
      end_date = max(b$date)
    )
  })
)

write.csv(
  benchmark_summary,
  "market_adjusted/01_benchmark_summary.csv",
  row.names = FALSE
)

print(benchmark_summary)


# 8. BENCHMARK DATE MATCHING

# Entry: listing-day index closing price.
#
# Exit: last trading day on or before
# the calendar-month anniversary.
#
# Exact IPO exit dates are unavailable.
# Therefore benchmark matching is approximate.

benchmark_match <- function(
    listing_date,
    months_forward,
    benchmark) {
  
  target <- listing_date %m+%
    months(months_forward)
  
  entry <- match(
    listing_date,
    benchmark$date
  )
  
  exit <- findInterval(
    as.numeric(target),
    as.numeric(benchmark$date)
  )
  
  output <- data.frame(
    target_date = target,
    benchmark_entry = as.Date(NA),
    benchmark_exit = as.Date(NA),
    entry_price = NA_real_,
    exit_price = NA_real_,
    date_gap = NA_real_,
    market_return = NA_real_,
    match_status = "Unmatched"
  )
  
  if (is.na(entry)) {
    
    output$match_status <- "Missing entry date"
    
    return(output)
  }
  
  output$benchmark_entry <-
    benchmark$date[entry]
  
  output$entry_price <-
    benchmark$close[entry]
  
  if (target > max(benchmark$date)) {
    
    output$match_status <- "Horizon not reached"
    
    return(output)
  }
  
  if (exit == 0 || exit <= entry) {
    
    output$match_status <- "Invalid exit date"
    
    return(output)
  }
  
  gap <- as.numeric(
    target - benchmark$date[exit]
  )
  
  output$date_gap <- gap
  
  if (gap > 7) {
    
    output$match_status <- "Exit gap above 7 days"
    
    return(output)
  }
  
  output$benchmark_exit <-
    benchmark$date[exit]
  
  output$exit_price <-
    benchmark$close[exit]
  
  output$market_return <- 100 * (
    benchmark$close[exit] /
      benchmark$close[entry] - 1
  )
  
  output$match_status <- "Matched"
  
  output
}


# 9. CREATE LONG-FORM DATASET

horizons <- c(
  month1 = 1,
  month3 = 3,
  month6 = 6,
  year1 = 12
)

rows <- vector(
  "list",
  nrow(ipo) * length(horizons)
)

k <- 0

for (i in seq_len(nrow(ipo))) {
  
  for (h in names(horizons)) {
    
    k <- k + 1
    
    benchmark <- benchmarks[[
      ipo$country[i]
    ]]
    
    matched <- benchmark_match(
      ipo$date[i],
      horizons[[h]],
      benchmark
    )
    
    rows[[k]] <- data.frame(
      
      country = ipo$country[i],
      symbol = ipo$symbol[i],
      listing_date = ipo$date[i],
      year = ipo$year[i],
      offer_price = ipo$offer_price[i],
      day1 = ipo$day1[i],
      horizon = h,
      months = horizons[[h]],
      
      secondary_return = ipo[[h]][i],
      
      matched
    )
  }
}

long <- do.call(rbind, rows)

long$country <- factor(
  long$country,
  levels = c("USA", "India")
)

long$horizon <- factor(
  long$horizon,
  levels = names(horizons)
)


# 10. RETURN VALIDATION

long$valid_secondary <- with(
  long,
  
  is.finite(secondary_return) &
    secondary_return >= -100 &
    is.finite(market_return) &
    market_return > -100
)

long$valid_primary <- with(
  long,
  
  valid_secondary &
    is.finite(day1) &
    day1 > -100
)

write.csv(
  long,
  "market_adjusted/02_date_matching_audit.csv",
  row.names = FALSE
)

d <- subset(
  long,
  valid_secondary
)

if (nrow(d) == 0) {
  
  stop("No valid IPO-benchmark observations.")
}

cat(
  "Valid IPO-horizon observations:",
  nrow(d), "\n"
)


# 11. CALCULATE ABNORMAL RETURNS

# Secondary investor enters at listing close.

d$secondary_bhar <-
  d$secondary_return - d$market_return

d$secondary_relative_wealth <- 100 * (
  (1 + d$secondary_return / 100) /
    (1 + d$market_return / 100) - 1
)


# 12. PRIMARY MARKET RETURNS

# Primary investor enters at the offer price.
# Both investors exit at the same horizon.

d$primary_return <- NA_real_

valid <- d$valid_primary

d$primary_return[valid] <- 100 * (
  
  (1 + d$day1[valid] / 100) *
    
    (1 + d$secondary_return[valid] / 100) - 1
)

# Common listing-date benchmark reference.
# Does not account for pre-listing capital costs.

d$primary_bhar_common_reference <-
  d$primary_return - d$market_return

d$primary_relative_wealth <- 100 * (
  
  (1 + d$primary_return / 100) /
    
    (1 + d$market_return / 100) - 1
)

d$access_gap <-
  d$primary_return - d$secondary_return

write.csv(
  d,
  "market_adjusted/03_market_adjusted_dataset.csv",
  row.names = FALSE
)


# 13. SAMPLE COVERAGE

coverage <- data.frame()

for (c in levels(long$country)) {
  
  for (h in levels(long$horizon)) {
    
    a <- subset(
      long,
      country == c &
        horizon == h
    )
    
    coverage <- rbind(
      coverage,
      
      data.frame(
        country = c,
        horizon = h,
        total = nrow(a),
        
        benchmark_matched = sum(
          a$match_status == "Matched"
        ),
        
        usable_secondary = sum(
          a$valid_secondary
        ),
        
        usable_primary = sum(
          a$valid_primary
        ),
        
        missing_secondary = sum(
          !a$valid_secondary
        )
      )
    )
  }
}

write.csv(
  coverage,
  "market_adjusted/04_sample_coverage.csv",
  row.names = FALSE
)

print(coverage)


# 14. SUMMARY STATISTICS

safe_mean <- function(x) {
  
  x <- x[is.finite(x)]
  
  if (length(x) == 0) return(NA_real_)
  
  mean(x)
}

safe_median <- function(x) {
  
  x <- x[is.finite(x)]
  
  if (length(x) == 0) return(NA_real_)
  
  median(x)
}

summarize_returns <- function(
    data,
    sample_name) {
  
  result <- data.frame()
  
  for (c in levels(data$country)) {
    
    for (h in levels(data$horizon)) {
      
      a <- subset(
        data,
        country == c &
          horizon == h
      )
      
      if (nrow(a) == 0) next
      
      paired <- subset(
        a,
        valid_primary
      )
      
      result <- rbind(
        result,
        
        data.frame(
          
          sample = sample_name,
          country = c,
          horizon = h,
          
          observations = nrow(a),
          
          paired_observations = nrow(paired),
          
          mean_market =
            mean(a$market_return),
          
          mean_secondary =
            mean(a$secondary_return),
          
          median_secondary =
            median(a$secondary_return),
          
          mean_bhar =
            mean(a$secondary_bhar),
          
          median_bhar =
            median(a$secondary_bhar),
          
          outperform_pct =
            100 * mean(a$secondary_bhar > 0),
          
          mean_relative_wealth =
            mean(a$secondary_relative_wealth),
          
          median_relative_wealth =
            median(a$secondary_relative_wealth),
          
          mean_primary =
            safe_mean(paired$primary_return),
          
          median_primary =
            safe_median(paired$primary_return),
          
          mean_secondary_paired =
            safe_mean(paired$secondary_return),
          
          median_secondary_paired =
            safe_median(paired$secondary_return),
          
          mean_primary_bhar =
            safe_mean(
              paired$primary_bhar_common_reference
            ),
          
          median_primary_bhar =
            safe_median(
              paired$primary_bhar_common_reference
            ),
          
          mean_access_gap =
            safe_mean(paired$access_gap),
          
          median_access_gap =
            safe_median(paired$access_gap)
        )
      )
    }
  }
  
  result
}


# 15. FULL AND RESTRICTED SAMPLES

# USA5 excludes American IPOs priced below $5.
# This does not reproduce all Ritter criteria.

d5 <- subset(
  d,
  
  country == "India" |
    
    (
      country == "USA" &
        is.finite(offer_price) &
        offer_price >= 5
    )
)

summary_full <- summarize_returns(
  d,
  "Full"
)

summary_5 <- summarize_returns(
  d5,
  "USA5"
)

summary_all <- rbind(
  summary_full,
  summary_5
)

write.csv(
  summary_all,
  "market_adjusted/05_return_summary.csv",
  row.names = FALSE
)

print(summary_all)


# 16. BOOTSTRAP CONFIDENCE INTERVALS

bootstrap_ci <- function(
    x,
    statistic = median,
    B = 5000) {
  
  x <- x[is.finite(x)]
  
  if (length(x) < 10) {
    
    return(c(NA_real_, NA_real_))
  }
  
  estimates <- replicate(
    B,
    
    statistic(
      sample(
        x,
        length(x),
        replace = TRUE
      )
    )
  )
  
  quantile(
    estimates,
    c(0.025, 0.975),
    names = FALSE
  )
}

bootstrap_results <- data.frame()

samples <- list(
  Full = d,
  USA5 = d5
)

for (s in names(samples)) {
  
  for (c in levels(d$country)) {
    
    for (h in levels(d$horizon)) {
      
      a <- subset(
        samples[[s]],
        country == c &
          horizon == h
      )
      
      if (nrow(a) < 10) next
      
      for (measure in c(
        "secondary_bhar",
        "secondary_relative_wealth",
        "access_gap"
      )) {
        
        x <- a[[measure]]
        
        x <- x[is.finite(x)]
        
        if (length(x) < 10) next
        
        mean_ci <- bootstrap_ci(
          x,
          mean
        )
        
        median_ci <- bootstrap_ci(
          x,
          median
        )
        
        bootstrap_results <- rbind(
          bootstrap_results,
          
          data.frame(
            sample = s,
            country = c,
            horizon = h,
            measure = measure,
            observations = length(x),
            
            mean = mean(x),
            mean_lower = mean_ci[1],
            mean_upper = mean_ci[2],
            
            median = median(x),
            median_lower = median_ci[1],
            median_upper = median_ci[2]
          )
        )
      }
    }
  }
}

write.csv(
  bootstrap_results,
  "market_adjusted/06_bootstrap_intervals.csv",
  row.names = FALSE
)


# 17. HYPOTHESIS TESTING

# One-sample t-test for average BHAR.
# Sign test for positive versus negative BHAR.

tests <- data.frame()

for (s in names(samples)) {
  
  for (c in levels(d$country)) {
    
    for (h in levels(d$horizon)) {
      
      a <- subset(
        samples[[s]],
        country == c &
          horizon == h
      )
      
      x <- a$secondary_bhar
      
      if (length(x) < 10) next
      
      t_p <- tryCatch(
        t.test(x, mu = 0)$p.value,
        error = function(e) NA_real_
      )
      
      nonzero <- x[x != 0]
      
      sign_p <- if (length(nonzero) > 0) {
        
        binom.test(
          sum(nonzero > 0),
          length(nonzero),
          p = 0.5
        )$p.value
        
      } else {
        
        NA_real_
      }
      
      tests <- rbind(
        tests,
        
        data.frame(
          sample = s,
          country = c,
          horizon = h,
          observations = length(x),
          mean_bhar = mean(x),
          median_bhar = median(x),
          mean_p_value = t_p,
          sign_p_value = sign_p
        )
      )
    }
  }
}

tests$mean_adjusted_p <- NA_real_
tests$sign_adjusted_p <- NA_real_

for (s in names(samples)) {
  
  index <- tests$sample == s
  
  tests$mean_adjusted_p[index] <- p.adjust(
    tests$mean_p_value[index],
    method = "holm"
  )
  
  tests$sign_adjusted_p[index] <- p.adjust(
    tests$sign_p_value[index],
    method = "holm"
  )
}

write.csv(
  tests,
  "market_adjusted/07_hypothesis_tests.csv",
  row.names = FALSE
)

print(tests)


# 18. ROBUST REGRESSION FUNCTION

extract_model <- function(
    model,
    sample_name,
    horizon_name,
    specification) {
  
  result <- coeftest(
    model,
    
    vcov. = vcovHC(
      model,
      type = "HC3"
    )
  )
  
  critical <- qt(
    0.975,
    df.residual(model)
  )
  
  data.frame(
    
    sample = sample_name,
    horizon = horizon_name,
    specification = specification,
    
    term = rownames(result),
    estimate = result[, 1],
    robust_se = result[, 2],
    p_value = result[, 4],
    
    lower_95 = result[, 1] -
      critical * result[, 2],
    
    upper_95 = result[, 1] +
      critical * result[, 2],
    
    observations = nobs(model),
    
    r_squared =
      summary(model)$r.squared,
    
    row.names = NULL
  )
}


# 19. CROSS-COUNTRY REGRESSIONS

# USA is the reference country.
#
# Positive countryIndia coefficient indicates
# higher Indian market-adjusted returns.

regression_results <- data.frame()

models <- list()

for (s in names(samples)) {
  
  for (h in levels(d$horizon)) {
    
    a <- subset(
      samples[[s]],
      horizon == h
    )
    
    a <- droplevels(a)
    
    if (
      nrow(a) < 30 ||
      length(unique(a$country)) < 2
    ) next
    
    matched <- subset(
      a,
      valid_primary
    )
    
    specifications <- list(
      
      Year_Control = lm(
        secondary_bhar ~ country + year,
        data = a
      )
    )
    
    if (
      nrow(matched) >= 30 &&
      length(unique(matched$country)) == 2
    ) {
      
      specifications$Year_Matched <- lm(
        secondary_bhar ~ country + year,
        data = matched
      )
      
      specifications$Day1_Control <- lm(
        secondary_bhar ~ country +
          year + day1,
        data = matched
      )
    }
    
    for (spec in names(specifications)) {
      
      fit <- specifications[[spec]]
      
      model_name <- paste(
        s, h, spec,
        sep = "_"
      )
      
      models[[model_name]] <- fit
      
      regression_results <- rbind(
        regression_results,
        
        extract_model(
          fit,
          s,
          h,
          spec
        )
      )
    }
  }
}

regression_results$adjusted_p <- NA_real_

target <- regression_results$term ==
  "countryIndia"

regression_results$adjusted_p[target] <-
  p.adjust(
    regression_results$p_value[target],
    method = "holm"
  )

write.csv(
  regression_results,
  "market_adjusted/08_country_regressions.csv",
  row.names = FALSE
)


# 20. BALANCED SAMPLE

# Retain IPOs with valid observations at
# all four holding periods.

key <- paste(
  d$country,
  d$symbol,
  sep = "_"
)

counts <- table(key)

complete_keys <- names(
  counts[counts == 4]
)

balanced <- d[
  key %in% complete_keys,
]

balanced_summary <- summarize_returns(
  balanced,
  "Balanced"
)

write.csv(
  balanced_summary,
  "market_adjusted/09_balanced_sample.csv",
  row.names = FALSE
)


# 21. YEARLY MARKET-ADJUSTED PERFORMANCE

yearly <- aggregate(
  
  secondary_bhar ~ country + year + horizon,
  
  data = d,
  
  FUN = function(x) {
    
    c(
      observations = length(x),
      mean = mean(x),
      median = median(x),
      positive_pct = 100 * mean(x > 0)
    )
  }
)

yearly <- do.call(
  data.frame,
  yearly
)

write.csv(
  yearly,
  "market_adjusted/10_yearly_results.csv",
  row.names = FALSE
)


# 22. PLOTTING FUNCTION

plot_comparison <- function(
    variable,
    filename,
    title_text,
    y_label) {
  
  india <- subset(
    summary_full,
    country == "India"
  )
  
  usa <- subset(
    summary_full,
    country == "USA"
  )
  
  india <- india[
    match(names(horizons), india$horizon),
  ]
  
  usa <- usa[
    match(names(horizons), usa$horizon),
  ]
  
  values <- rbind(
    India = india[[variable]],
    USA = usa[[variable]]
  )
  
  limits <- range(
    c(0, values),
    na.rm = TRUE
  )
  
  if (diff(limits) == 0) {
    
    limits <- c(-1, 1)
  }
  
  png(
    file.path(
      "market_adjusted",
      filename
    ),
    width = 1600,
    height = 1000,
    res = 150
  )
  
  barplot(
    values,
    beside = TRUE,
    
    col = c(
      "darkorange",
      "steelblue"
    ),
    
    names.arg = c(
      "1 Month",
      "3 Months",
      "6 Months",
      "1 Year"
    ),
    
    ylim = limits * 1.2,
    ylab = y_label,
    main = title_text,
    legend.text = TRUE,
    
    args.legend = list(
      x = "topright",
      bty = "n"
    )
  )
  
  abline(h = 0, lty = 2)
  
  dev.off()
}


# 23. GRAPH: MEDIAN ABNORMAL RETURNS

plot_comparison(
  "median_bhar",
  "11_median_abnormal_returns.png",
  "Median Market-Adjusted IPO Returns",
  "Abnormal Return (Percentage Points)"
)


# 24. GRAPH: MEAN ABNORMAL RETURNS

plot_comparison(
  "mean_bhar",
  "12_mean_abnormal_returns.png",
  "Mean Market-Adjusted IPO Returns",
  "Abnormal Return (Percentage Points)"
)


# 25. GRAPH: BENCHMARK OUTPERFORMANCE

plot_comparison(
  "outperform_pct",
  "13_benchmark_outperformance.png",
  "Percentage of IPOs Beating Their Benchmark",
  "Outperforming IPOs (%)"
)


# 26. GRAPH: RELATIVE WEALTH

plot_comparison(
  "median_relative_wealth",
  "14_relative_wealth.png",
  "Median Relative Wealth Performance",
  "Relative Wealth Return (%)"
)


# 27. GRAPH: PRIMARY VS SECONDARY RETURNS

png(
  "market_adjusted/15_primary_secondary_access.png",
  width = 1800,
  height = 1000,
  res = 150
)

par(mfrow = c(1, 2))

for (c in c("India", "USA")) {
  
  a <- subset(
    summary_full,
    country == c
  )
  
  a <- a[
    match(names(horizons), a$horizon),
  ]
  
  values <- rbind(
    Primary = a$median_primary,
    Secondary = a$median_secondary_paired
  )
  
  barplot(
    values,
    beside = TRUE,
    col = c("darkorange", "steelblue"),
    
    names.arg = c(
      "1M", "3M", "6M", "1Y"
    ),
    
    main = paste(c, "Market Access"),
    ylab = "Median Return (%)",
    
    ylim = range(
      c(0, values),
      na.rm = TRUE
    ) * 1.2,
    
    legend.text = TRUE,
    
    args.legend = list(
      x = "topright",
      bty = "n"
    )
  )
  
  abline(h = 0, lty = 2)
}

dev.off()


# 28. GRAPH: BOOTSTRAP CONFIDENCE INTERVALS

ci <- subset(
  bootstrap_results,
  
  sample == "Full" &
    measure == "secondary_bhar"
)

png(
  "market_adjusted/16_abnormal_return_intervals.png",
  width = 1600,
  height = 1100,
  res = 150
)

par(mar = c(5, 12, 4, 2))

positions <- rev(
  seq_len(nrow(ci))
)

plot(
  ci$median,
  positions,
  pch = 19,
  
  col = ifelse(
    ci$country == "India",
    "darkorange",
    "steelblue"
  ),
  
  xlim = range(
    c(
      0,
      ci$median_lower,
      ci$median_upper
    ),
    na.rm = TRUE
  ),
  
  ylim = c(
    0.5,
    nrow(ci) + 0.5
  ),
  
  yaxt = "n",
  xlab = "Median Abnormal Return (pp)",
  ylab = "",
  main = "Median BHAR: Bootstrap 95% Intervals"
)

axis(
  2,
  at = positions,
  
  labels = paste(
    ci$country,
    ci$horizon
  ),
  
  las = 1
)

arrows(
  ci$median_lower,
  positions,
  ci$median_upper,
  positions,
  angle = 90,
  code = 3,
  length = 0.05
)

abline(
  v = 0,
  col = "red",
  lty = 2
)

dev.off()


# 29. GRAPH: COUNTRY REGRESSION EFFECTS

effects <- subset(
  regression_results,
  
  term == "countryIndia" &
    specification == "Year_Control"
)

png(
  "market_adjusted/17_country_effects.png",
  width = 1600,
  height = 1100,
  res = 150
)

par(mar = c(5, 12, 4, 2))

positions <- rev(
  seq_len(nrow(effects))
)

plot(
  effects$estimate,
  positions,
  pch = 19,
  col = "steelblue",
  
  xlim = range(
    c(
      0,
      effects$lower_95,
      effects$upper_95
    ),
    na.rm = TRUE
  ),
  
  ylim = c(
    0.5,
    nrow(effects) + 0.5
  ),
  
  yaxt = "n",
  xlab = "India Minus USA (Percentage Points)",
  ylab = "",
  main = "Market-Adjusted Country Effects"
)

axis(
  2,
  at = positions,
  
  labels = paste(
    effects$sample,
    effects$horizon
  ),
  
  las = 1
)

arrows(
  effects$lower_95,
  positions,
  effects$upper_95,
  positions,
  angle = 90,
  code = 3,
  length = 0.05
)

abline(
  v = 0,
  col = "red",
  lty = 2
)

dev.off()


# 30. GRAPH: BENCHMARK PERFORMANCE

# Normalize both benchmarks using a common
# starting trading date.

common_dates <- intersect(
  as.character(nifty$date),
  as.character(sp500$date)
)

common_start <- as.Date(
  min(common_dates)
)

nifty_plot <- subset(
  nifty,
  date >= common_start
)

sp500_plot <- subset(
  sp500,
  date >= common_start
)

nifty_index <- 100 *
  nifty_plot$close /
  nifty_plot$close[1]

sp500_index <- 100 *
  sp500_plot$close /
  sp500_plot$close[1]

png(
  "market_adjusted/18_benchmark_performance.png",
  width = 1600,
  height = 1000,
  res = 150
)

plot(
  nifty_plot$date,
  nifty_index,
  type = "l",
  col = "darkorange",
  lwd = 2,
  
  ylim = range(
    c(nifty_index, sp500_index)
  ),
  
  xlab = "Date",
  ylab = "Normalized Price Index",
  main = "Nifty 50 vs S&P 500"
)

lines(
  sp500_plot$date,
  sp500_index,
  col = "steelblue",
  lwd = 2
)

legend(
  "topleft",
  
  legend = c(
    "Nifty 50",
    "S&P 500"
  ),
  
  col = c(
    "darkorange",
    "steelblue"
  ),
  
  lwd = 2,
  bty = "n"
)

abline(h = 100, lty = 2)

dev.off()


# 31. SAVE MODEL OBJECTS

saveRDS(
  models,
  "market_adjusted/19_model_objects.rds"
)

capture.output(
  sessionInfo(),
  file = "market_adjusted/20_session_information.txt"
)


# 32. OUTLIER ROBUSTNESS

# Winsorize abnormal returns within
# each country and holding period.

winsorize <- function(x, p = 0.01) {
  
  limits <- quantile(
    x,
    c(p, 1 - p),
    na.rm = TRUE
  )
  
  pmax(
    limits[1],
    pmin(x, limits[2])
  )
}

robustness <- data.frame()

for (s in names(samples)) {
  
  for (h in levels(d$horizon)) {
    
    a <- subset(
      samples[[s]],
      horizon == h
    )
    
    if (
      nrow(a) < 30 ||
      length(unique(a$country)) < 2
    ) next
    
    a$bhar_winsorized <- ave(
      a$secondary_bhar,
      a$country,
      FUN = winsorize
    )
    
    original <- lm(
      secondary_bhar ~ country + year,
      data = a
    )
    
    winsorized <- lm(
      bhar_winsorized ~ country + year,
      data = a
    )
    
    robustness <- rbind(
      robustness,
      
      extract_model(
        original,
        s,
        h,
        "Original"
      ),
      
      extract_model(
        winsorized,
        s,
        h,
        "Winsorized_1_99"
      )
    )
  }
}

write.csv(
  robustness,
  "market_adjusted/21_robustness_checks.csv",
  row.names = FALSE
)


# 33. PAIRED HORIZON COMPARISON

# Compare 1-year and 1-month BHAR
# using the same IPOs.

short <- subset(
  balanced,
  horizon == "month1",
  select = c(
    country,
    symbol,
    secondary_bhar
  )
)

names(short)[3] <- "bhar_1m"

annual <- subset(
  balanced,
  horizon == "year1",
  select = c(
    country,
    symbol,
    secondary_bhar
  )
)

names(annual)[3] <- "bhar_1y"

paired <- merge(
  short,
  annual,
  by = c("country", "symbol")
)

paired$change <-
  paired$bhar_1y - paired$bhar_1m

horizon_tests <- data.frame()

for (c in c("India", "USA")) {
  
  a <- subset(
    paired,
    country == c
  )
  
  if (nrow(a) < 10) next
  
  test <- tryCatch(
    t.test(a$change, mu = 0),
    error = function(e) NULL
  )
  
  horizon_tests <- rbind(
    horizon_tests,
    
    data.frame(
      country = c,
      observations = nrow(a),
      
      mean_1m = mean(a$bhar_1m),
      mean_1y = mean(a$bhar_1y),
      
      mean_change = mean(a$change),
      median_change = median(a$change),
      
      p_value = if (is.null(test)) {
        NA_real_
      } else {
        test$p.value
      }
    )
  )
}

if (nrow(horizon_tests) > 0) {
  
  horizon_tests$adjusted_p <- p.adjust(
    horizon_tests$p_value,
    method = "holm"
  )
}

write.csv(
  horizon_tests,
  "market_adjusted/22_paired_horizon_tests.csv",
  row.names = FALSE
)


# 34. BENCHMARK MATCHING SENSITIVITY

# Restrict analysis to observations where
# benchmark exit is within 1 calendar day
# of the target anniversary.

strict <- subset(
  d,
  date_gap <= 1
)

strict_summary <- summarize_returns(
  strict,
  "Strict_Date_Matching"
)

write.csv(
  strict_summary,
  "market_adjusted/23_date_sensitivity.csv",
  row.names = FALSE
)


# 35. FINAL CONFIRMATION

cat("\n====================================")
cat("\nSTAGE 6 COMPLETED SUCCESSFULLY")
cat("\n====================================")

cat(
  "\nInitial IPO observations:",
  nrow(ipo)
)

cat(
  "\nValid IPO-horizon observations:",
  nrow(d)
)

cat(
  "\nBalanced sample IPOs:",
  length(complete_keys)
)

cat("\n\nBENCHMARK COVERAGE:\n")

print(benchmark_summary)

cat("\n\nMARKET-ADJUSTED RETURNS:\n")

print(
  summary_full[, c(
    "country",
    "horizon",
    "observations",
    "mean_bhar",
    "median_bhar",
    "outperform_pct"
  )]
)

cat("\n\nCOUNTRY REGRESSION EFFECTS:\n")

print(effects)

cat("\n\nPAIRED HORIZON TESTS:\n")

print(horizon_tests)

cat("\n\nFILES GENERATED:\n")

print(
  list.files("market_adjusted")
)

cat(
  "\nOutput directory:",
  file.path(
    getwd(),
    "market_adjusted"
  )
)

cat("\n====================================\n")
