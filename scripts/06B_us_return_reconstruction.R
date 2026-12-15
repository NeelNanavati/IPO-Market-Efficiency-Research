
# ============================================================
# THE ECONOMICS OF IPO ACCESS
# Author: Neel Nanavati
# Stage 6B: US IPO Return Reconstruction
# Yahoo Finance Independent Validation
# ============================================================


# 1. WORKING DIRECTORY

possible_dirs <- path.expand(c(
  "~/Downloads/IPO Research ",
  "~/Downloads/IPO Research",
  getwd(),
  dirname(getwd())
))

root <- NULL

for (p in possible_dirs) {
  
  if (dir.exists(p)) {
    
    files <- list.files(
      p,
      pattern = "^10_IPO_master_flagged\\.csv$",
      recursive = TRUE,
      full.names = TRUE
    )
    
    if (length(files) > 0) {
      
      root <- p
      master_path <- files[1]
      break
    }
  }
}

if (is.null(root)) {
  
  stop("IPO Research directory not found.")
}

setwd(root)

dir.create(
  "us_reconstruction",
  showWarnings = FALSE
)

dir.create(
  "us_reconstruction/raw_prices",
  showWarnings = FALSE
)

dir.create(
  "us_reconstruction/corporate_actions",
  showWarnings = FALSE
)

cat("Working directory:", getwd(), "\n")


# 2. PACKAGES

packages <- c(
  "quantmod",
  "lubridate"
)

for (p in packages) {
  
  if (!requireNamespace(p, quietly = TRUE)) {
    
    install.packages(
      p,
      repos = "https://cloud.r-project.org"
    )
  }
}

library(quantmod)
library(lubridate)

options(timeout = 60)

set.seed(123)


# 3. IMPORT MASTER DATASET

master <- read.csv(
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
  "year1"
)

stopifnot(
  all(required %in% names(master))
)

master$date <- as.Date(master$date)

numeric_columns <- c(
  "offer_price",
  "day1",
  "month1",
  "month3",
  "month6",
  "year1"
)

for (v in numeric_columns) {
  
  master[[v]] <- suppressWarnings(
    as.numeric(
      as.character(master[[v]])
    )
  )
}

usa <- subset(
  master,
  country == "USA" &
    !is.na(date) &
    lubridate::year(date) %in% 2023:2025
)

usa$symbol <- trimws(
  as.character(usa$symbol)
)

stopifnot(
  !anyDuplicated(usa$symbol)
)

cat(
  "American IPO observations:",
  nrow(usa), "\n"
)


# 4. PREPARE TICKERS

usa$yahoo_symbol <- gsub(
  "\\.",
  "-",
  toupper(usa$symbol)
)

usa$cache_id <- paste0(
  seq_len(nrow(usa)),
  "_",
  gsub(
    "[^A-Za-z0-9_-]",
    "_",
    usa$yahoo_symbol
  )
)

# Fixed research cutoff.
# Avoid downloading future observations.

cutoff <- min(
  Sys.Date(),
  as.Date("2026-12-14")
)

write.csv(
  usa,
  "us_reconstruction/01_US_IPO_input.csv",
  row.names = FALSE
)


# 5. DOWNLOAD HISTORICAL PRICES

download_prices <- function(
    ticker,
    listing_date,
    cache_id) {
  
  path <- file.path(
    "us_reconstruction/raw_prices",
    paste0(cache_id, ".csv")
  )
  
  # Reuse previously downloaded data.
  
  if (file.exists(path)) {
    
    cached <- tryCatch(
      read.csv(path),
      error = function(e) NULL
    )
    
    if (
      !is.null(cached) &&
      nrow(cached) > 0 &&
      all(c(
        "date", "close", "adjusted"
      ) %in% names(cached))
    ) {
      
      cached$date <- as.Date(cached$date)
      
      return(list(
        data = cached,
        status = "Cached",
        error = NA_character_
      ))
    }
  }
  
  last_error <- NA_character_
  
  # Maximum of two attempts per ticker.
  
  for (attempt in 1:2) {
    
    result <- tryCatch(
      
      {
        
        prices <- getSymbols(
          ticker,
          src = "yahoo",
          from = listing_date - 7,
          to = cutoff + 1,
          auto.assign = FALSE,
          warnings = FALSE
        )
        
        if (NROW(prices) == 0) {
          
          stop("Empty price history")
        }
        
        data.frame(
          date = as.Date(index(prices)),
          open = as.numeric(Op(prices)),
          high = as.numeric(Hi(prices)),
          low = as.numeric(Lo(prices)),
          close = as.numeric(Cl(prices)),
          adjusted = as.numeric(Ad(prices)),
          volume = as.numeric(Vo(prices))
        )
      },
      
      error = function(e) {
        
        last_error <<- conditionMessage(e)
        
        NULL
      }
    )
    
    if (
      !is.null(result) &&
      nrow(result) > 0
    ) {
      
      write.csv(
        result,
        path,
        row.names = FALSE
      )
      
      return(list(
        data = result,
        status = "Downloaded",
        error = NA_character_
      ))
    }
    
    Sys.sleep(2)
  }
  
  list(
    data = NULL,
    status = "Failed",
    error = last_error
  )
}


# 6. DOWNLOAD STOCK SPLIT RECORDS

download_splits <- function(
    ticker,
    listing_date,
    cache_id) {
  
  path <- file.path(
    "us_reconstruction/corporate_actions",
    paste0(cache_id, "_splits.csv")
  )
  
  if (file.exists(path)) {
    
    cached <- tryCatch(
      read.csv(path),
      error = function(e) NULL
    )
    
    if (
      !is.null(cached) &&
      all(c("date", "ratio") %in% names(cached))
    ) {
      
      cached$date <- as.Date(cached$date)
      
      return(list(
        data = cached,
        status = "Cached"
      ))
    }
  }
  
  result <- tryCatch(
    
    {
      
      splits <- getSplits(
        ticker,
        src = "yahoo",
        from = listing_date,
        to = cutoff + 1,
        auto.assign = FALSE
      )
      
      if (
        is.null(splits) ||
        NROW(splits) == 0
      ) {
        
        data.frame(
          date = as.Date(character()),
          ratio = numeric()
        )
        
      } else {
        
        data.frame(
          date = as.Date(index(splits)),
          ratio = as.numeric(splits)
        )
      }
    },
    
    error = function(e) NULL
  )
  
  if (is.null(result)) {
    
    return(list(
      data = NULL,
      status = "Unavailable"
    ))
  }
  
  write.csv(
    result,
    path,
    row.names = FALSE
  )
  
  list(
    data = result,
    status = "Retrieved"
  )
}


# 7. RETURN CALCULATION FUNCTION

calculate_returns <- function(
    prices,
    listing_date) {
  
  horizons <- c(
    month1 = 1,
    month3 = 3,
    month6 = 6,
    year1 = 12
  )
  
  prices <- subset(
    prices,
    !is.na(date) &
      date <= cutoff &
      is.finite(close) &
      close > 0
  )
  
  prices <- prices[
    order(prices$date),
  ]
  
  prices <- prices[
    !duplicated(prices$date),
  ]
  
  output <- list(
    first_available = as.Date(NA),
    last_available = as.Date(NA),
    prelisting_observations = NA_integer_,
    listing_close = NA_real_,
    listing_adjusted = NA_real_,
    listing_match = FALSE
  )
  
  for (h in names(horizons)) {
    
    output[[h]] <- NA_real_
    
    output[[paste0(h, "_total")]] <-
      NA_real_
    
    output[[paste0(h, "_exit")]] <-
      as.Date(NA)
    
    output[[paste0(h, "_gap")]] <-
      NA_real_
    
    output[[paste0(h, "_status")]] <-
      "Not evaluated"
  }
  
  if (nrow(prices) == 0) {
    
    return(as.data.frame(output))
  }
  
  output$first_available <- min(prices$date)
  
  output$last_available <- max(prices$date)
  
  output$prelisting_observations <- sum(
    prices$date < listing_date
  )
  
  # Require an exact listing-day observation.
  # Do not substitute a later trading date.
  
  entry <- match(
    listing_date,
    prices$date
  )
  
  if (is.na(entry)) {
    
    return(as.data.frame(output))
  }
  
  output$listing_match <- TRUE
  
  output$listing_close <-
    prices$close[entry]
  
  output$listing_adjusted <-
    prices$adjusted[entry]
  
  for (h in names(horizons)) {
    
    target <- listing_date %m+%
      months(horizons[[h]])
    
    if (target > cutoff) {
      
      output[[paste0(h, "_status")]] <-
        "Horizon not reached"
      
      next
    }
    
    # Last trading day on or before anniversary.
    
    exit <- findInterval(
      as.numeric(target),
      as.numeric(prices$date)
    )
    
    if (exit == 0 || exit <= entry) {
      
      output[[paste0(h, "_status")]] <-
        "Missing exit price"
      
      next
    }
    
    gap <- as.numeric(
      target - prices$date[exit]
    )
    
    output[[paste0(h, "_gap")]] <- gap
    
    if (gap > 7) {
      
      output[[paste0(h, "_status")]] <-
        "Stale or missing price"
      
      next
    }
    
    output[[paste0(h, "_exit")]] <-
      prices$date[exit]
    
    # Split-adjusted price return.
    
    output[[h]] <- 100 * (
      prices$close[exit] /
        prices$close[entry] - 1
    )
    
    # Dividend-adjusted return proxy.
    
    if (
      is.finite(prices$adjusted[entry]) &&
      is.finite(prices$adjusted[exit]) &&
      prices$adjusted[entry] > 0 &&
      prices$adjusted[exit] > 0
    ) {
      
      output[[paste0(h, "_total")]] <-
        100 * (
          prices$adjusted[exit] /
            prices$adjusted[entry] - 1
        )
    }
    
    output[[paste0(h, "_status")]] <-
      "Matched"
  }
  
  as.data.frame(output)
}


# 8. MAIN RECONSTRUCTION LOOP

results <- vector(
  "list",
  nrow(usa)
)

download_log <- vector(
  "list",
  nrow(usa)
)

for (i in seq_len(nrow(usa))) {
  
  ticker <- usa$yahoo_symbol[i]
  
  listing_date <- usa$date[i]
  
  cache_id <- usa$cache_id[i]
  
  cat(
    "\n",
    i, "/", nrow(usa),
    ticker,
    as.character(listing_date),
    "\n"
  )
  
  downloaded <- download_prices(
    ticker,
    listing_date,
    cache_id
  )
  
  download_log[[i]] <- data.frame(
    symbol = usa$symbol[i],
    yahoo_symbol = ticker,
    listing_date = listing_date,
    status = downloaded$status,
    error = downloaded$error,
    
    observations = if (
      is.null(downloaded$data)
    ) {
      
      0
      
    } else {
      
      nrow(downloaded$data)
    }
  )
  
  if (is.null(downloaded$data)) {
    
    cat("Price retrieval failed.\n")
    
  } else {
    
    reconstructed <- calculate_returns(
      downloaded$data,
      listing_date
    )
    
    split_result <- download_splits(
      ticker,
      listing_date,
      cache_id
    )
    
    reconstructed$split_status <-
      split_result$status
    
    reconstructed$split_count <-
      if (is.null(split_result$data)) {
        
        NA_integer_
        
      } else {
        
        nrow(split_result$data)
      }
    
    reconstructed$split_factor <-
      if (
        is.null(split_result$data)
      ) {
        
        NA_real_
        
      } else if (
        nrow(split_result$data) == 0
      ) {
        
        1
        
      } else {
        
        prod(split_result$data$ratio)
      }
    
    # Do not automatically compare a split-
    # adjusted closing price with an original
    # offer price when split history is uncertain.
    
    reconstructed$day1_candidate <- NA_real_
    
    if (
      isTRUE(reconstructed$listing_match) &&
      is.finite(usa$offer_price[i]) &&
      usa$offer_price[i] > 0 &&
      !is.na(reconstructed$split_count) &&
      reconstructed$split_count == 0
    ) {
      
      reconstructed$day1_candidate <- 100 * (
        reconstructed$listing_close /
          usa$offer_price[i] - 1
      )
    }
    
    reconstructed$symbol <- usa$symbol[i]
    
    reconstructed$yahoo_symbol <- ticker
    
    results[[i]] <- reconstructed
    
    cat(
      "Listing match:",
      reconstructed$listing_match,
      "\n"
    )
    
    cat(
      "Reconstructed one-year return:",
      reconstructed$year1,
      "\n"
    )
  }
  
  # Save progress after every company.
  
  current_log <- do.call(
    rbind,
    download_log[
      !vapply(
        download_log,
        is.null,
        logical(1)
      )
    ]
  )
  
  write.csv(
    current_log,
    "us_reconstruction/02_download_log.csv",
    row.names = FALSE
  )
  
  completed <- results[
    !vapply(
      results,
      is.null,
      logical(1)
    )
  ]
  
  if (length(completed) > 0) {
    
    write.csv(
      do.call(rbind, completed),
      "us_reconstruction/03_reconstructed_returns.csv",
      row.names = FALSE
    )
  }
  
  # Reduce rapid repeated requests.
  
  Sys.sleep(0.8)
}


# 9. COMBINE RECONSTRUCTED RESULTS

completed <- results[
  !vapply(
    results,
    is.null,
    logical(1)
  )
]

if (length(completed) == 0) {
  
  stop(
    "No successful downloads. Check download log."
  )
}

reconstructed <- do.call(
  rbind,
  completed
)

write.csv(
  reconstructed,
  "us_reconstruction/03_reconstructed_returns.csv",
  row.names = FALSE
)


# 10. COMPARE WITH ORIGINAL RETURNS

comparison <- merge(
  usa,
  reconstructed,
  by = "symbol",
  all.x = TRUE,
  suffixes = c("_original", "_yahoo")
)

horizons <- c(
  "month1",
  "month3",
  "month6",
  "year1"
)

for (h in horizons) {
  
  original <- paste0(h, "_original")
  
  yahoo <- paste0(h, "_yahoo")
  
  difference <- paste0(h, "_difference")
  
  comparison[[difference]] <-
    comparison[[yahoo]] -
    comparison[[original]]
}

comparison$day1_difference <-
  comparison$day1_candidate -
  comparison$day1

# Check alternative interpretation:
# original aftermarket returns might be
# measured from the offer price.

for (h in horizons) {
  
  candidate <- paste0(
    h,
    "_offer_based_candidate"
  )
  
  comparison[[candidate]] <- 100 * (
    
    (1 + comparison$day1_candidate / 100) *
      
      (1 + comparison[[
        paste0(h, "_yahoo")
      ]] / 100) - 1
  )
}

write.csv(
  comparison,
  "us_reconstruction/04_return_comparison.csv",
  row.names = FALSE
)


# 11. DATA QUALITY FLAGS

comparison$flag_missing_prices <-
  is.na(comparison$first_available)

comparison$flag_listing_mismatch <-
  is.na(comparison$listing_match) |
  !comparison$listing_match

comparison$flag_prelisting_history <-
  !is.na(comparison$prelisting_observations) &
  comparison$prelisting_observations > 0

comparison$flag_split <-
  !is.na(comparison$split_count) &
  comparison$split_count > 0

comparison$flag_split_unknown <-
  is.na(comparison$split_count)

comparison$flag_day1_discrepancy <-
  !is.na(comparison$day1_difference) &
  abs(comparison$day1_difference) > 10

comparison$flag_year1_discrepancy <-
  !is.na(comparison$year1_difference) &
  abs(comparison$year1_difference) > 10

comparison$flag_extreme_original <-
  is.finite(comparison$day1) &
  abs(comparison$day1) > 100

write.csv(
  comparison,
  "us_reconstruction/05_quality_flags.csv",
  row.names = FALSE
)


# 12. DOWNLOAD COVERAGE

coverage <- data.frame(
  metric = c(
    "Initial US IPOs",
    "Successful price retrieval",
    "Missing price histories",
    "Exact listing-date match",
    "Prelisting price history",
    "Reported stock splits",
    "Unknown split history",
    "Day1 discrepancy above 10pp",
    "Year1 discrepancy above 10pp"
  ),
  
  observations = c(
    nrow(comparison),
    
    sum(
      !comparison$flag_missing_prices
    ),
    
    sum(
      comparison$flag_missing_prices
    ),
    
    sum(
      !comparison$flag_listing_mismatch
    ),
    
    sum(
      comparison$flag_prelisting_history
    ),
    
    sum(comparison$flag_split),
    
    sum(comparison$flag_split_unknown),
    
    sum(comparison$flag_day1_discrepancy),
    
    sum(comparison$flag_year1_discrepancy)
  )
)

write.csv(
  coverage,
  "us_reconstruction/06_coverage_summary.csv",
  row.names = FALSE
)

print(coverage)


# 13. MATCHED SAMPLE COMPARISON

summary_results <- data.frame()

for (h in horizons) {
  
  original <- comparison[[
    paste0(h, "_original")
  ]]
  
  yahoo <- comparison[[
    paste0(h, "_yahoo")
  ]]
  
  valid <- is.finite(original) &
    is.finite(yahoo)
  
  if (sum(valid) < 2) next
  
  difference <- yahoo[valid] -
    original[valid]
  
  summary_results <- rbind(
    summary_results,
    
    data.frame(
      horizon = h,
      matched_IPOs = sum(valid),
      
      original_mean =
        mean(original[valid]),
      
      reconstructed_mean =
        mean(yahoo[valid]),
      
      original_median =
        median(original[valid]),
      
      reconstructed_median =
        median(yahoo[valid]),
      
      mean_difference =
        mean(difference),
      
      median_difference =
        median(difference),
      
      mean_absolute_error =
        mean(abs(difference)),
      
      within_5pp =
        100 * mean(abs(difference) <= 5),
      
      within_10pp =
        100 * mean(abs(difference) <= 10),
      
      spearman_correlation = cor(
        original[valid],
        yahoo[valid],
        method = "spearman"
      )
    )
  )
}

write.csv(
  summary_results,
  "us_reconstruction/07_matched_return_summary.csv",
  row.names = FALSE
)

print(summary_results)


# 14. INVESTIGATE ORIGINAL RETURN DEFINITION

definition_tests <- data.frame()

for (h in horizons) {
  
  original <- comparison[[
    paste0(h, "_original")
  ]]
  
  listing_based <- comparison[[
    paste0(h, "_yahoo")
  ]]
  
  offer_based <- comparison[[
    paste0(h, "_offer_based_candidate")
  ]]
  
  valid <- is.finite(original) &
    is.finite(listing_based) &
    is.finite(offer_based) &
    !comparison$flag_prelisting_history
  
  if (sum(valid) < 10) next
  
  error_listing <- abs(
    original[valid] -
      listing_based[valid]
  )
  
  error_offer <- abs(
    original[valid] -
      offer_based[valid]
  )
  
  definition_tests <- rbind(
    definition_tests,
    
    data.frame(
      horizon = h,
      observations = sum(valid),
      
      listing_based_MAE =
        mean(error_listing),
      
      offer_based_MAE =
        mean(error_offer),
      
      listing_based_median_error =
        median(error_listing),
      
      offer_based_median_error =
        median(error_offer),
      
      listing_based_closer_pct =
        100 * mean(
          error_listing < error_offer
        )
    )
  )
}

write.csv(
  definition_tests,
  "us_reconstruction/08_return_definition_tests.csv",
  row.names = FALSE
)


# 15. MISSING DATA AND SELECTION BIAS

missingness <- data.frame()

for (h in horizons) {
  
  original <- comparison[[
    paste0(h, "_original")
  ]]
  
  yahoo <- comparison[[
    paste0(h, "_yahoo")
  ]]
  
  available <- is.finite(yahoo)
  
  for (group in c(TRUE, FALSE)) {
    
    index <- available == group
    
    x <- original[
      index & is.finite(original)
    ]
    
    missingness <- rbind(
      missingness,
      
      data.frame(
        horizon = h,
        yahoo_available = group,
        IPOs = sum(index),
        original_returns_available = length(x),
        
        original_mean = if (
          length(x) > 0
        ) mean(x) else NA_real_,
        
        original_median = if (
          length(x) > 0
        ) median(x) else NA_real_
      )
    )
  }
}

write.csv(
  missingness,
  "us_reconstruction/09_missingness_analysis.csv",
  row.names = FALSE
)


# 16. PRIORITY MANUAL AUDIT

audit <- subset(
  comparison,
  
  flag_missing_prices |
    flag_listing_mismatch |
    flag_prelisting_history |
    flag_split |
    flag_split_unknown |
    flag_day1_discrepancy |
    flag_year1_discrepancy |
    flag_extreme_original
)

audit <- audit[
  order(
    abs(audit$year1_difference),
    decreasing = TRUE,
    na.last = TRUE
  ),
]

write.csv(
  audit,
  "us_reconstruction/10_priority_audit.csv",
  row.names = FALSE
)


# 17. SAMPLE SENSITIVITY

# These are diagnostic samples.
# They are not yet Ritter-compatible samples.

samples <- list(
  
  Full = comparison,
  
  USA5 = subset(
    comparison,
    is.finite(offer_price) &
      offer_price >= 5
  ),
  
  Exact_Listing_Match = subset(
    comparison,
    !flag_listing_mismatch &
      !flag_prelisting_history
  ),
  
  USA5_Exact_Match = subset(
    comparison,
    is.finite(offer_price) &
      offer_price >= 5 &
      !flag_listing_mismatch &
      !flag_prelisting_history
  )
)

sample_summary <- data.frame()

for (s in names(samples)) {
  
  a <- samples[[s]]
  
  for (h in horizons) {
    
    x <- a[[paste0(h, "_yahoo")]]
    
    x <- x[is.finite(x)]
    
    if (length(x) == 0) next
    
    sample_summary <- rbind(
      sample_summary,
      
      data.frame(
        sample = s,
        horizon = h,
        observations = length(x),
        mean = mean(x),
        median = median(x),
        sd = sd(x),
        positive_pct = 100 * mean(x > 0)
      )
    )
  }
}

write.csv(
  sample_summary,
  "us_reconstruction/11_sample_sensitivity.csv",
  row.names = FALSE
)


# 18. CREATE PROVISIONAL REVISED MASTER

# Preserve the original master.
# Replace only independently reconstructed
# US aftermarket returns in a separate copy.
#
# Unavailable reconstructed returns remain NA.
# Do not silently substitute original values.

revised <- master

us_index <- which(
  revised$country == "USA" &
    !is.na(revised$date) &
    lubridate::year(revised$date) %in% 2023:2025
)

matched <- match(
  revised$symbol[us_index],
  comparison$symbol
)

revised$return_source <- ifelse(
  revised$country == "India",
  "Original India",
  "Original USA"
)

revised$return_source[us_index] <-
  "Yahoo provisional"

for (h in horizons) {
  
  values <- comparison[[
    paste0(h, "_yahoo")
  ]][matched]
  
  invalid <- comparison$flag_listing_mismatch[
    matched
  ] |
    
    comparison$flag_prelisting_history[
      matched
    ]
  
  values[
    is.na(invalid) | invalid
  ] <- NA_real_
  
  revised[[h]][us_index] <- values
}

# Retain original day1 returns until the
# offer-price and split audit is complete.

write.csv(
  revised,
  "us_reconstruction/12_master_provisional.csv",
  row.names = FALSE
)


# 19. GRAPH: ORIGINAL VS RECONSTRUCTED

if (nrow(summary_results) > 0) {
  
  png(
    "us_reconstruction/13_return_comparison.png",
    width = 1600,
    height = 1000,
    res = 150
  )
  
  barplot(
    rbind(
      Original = summary_results$original_median,
      
      Reconstructed =
        summary_results$reconstructed_median
    ),
    
    beside = TRUE,
    
    col = c(
      "steelblue",
      "darkorange"
    ),
    
    names.arg = summary_results$horizon,
    
    main = "US IPO Median Returns: Matched Sample",
    
    ylab = "Return (%)",
    
    legend.text = TRUE,
    
    args.legend = list(
      x = "topright",
      bty = "n"
    )
  )
  
  abline(h = 0, lty = 2)
  
  dev.off()
}


# 20. GRAPH: ONE-YEAR RETURN DISCREPANCIES

valid <- with(
  comparison,
  
  is.finite(year1_original) &
    is.finite(year1_yahoo)
)

if (sum(valid) > 1) {
  
  png(
    "us_reconstruction/14_year1_scatter.png",
    width = 1400,
    height = 1200,
    res = 150
  )
  
  plot(
    comparison$year1_original[valid],
    comparison$year1_yahoo[valid],
    
    pch = 19,
    
    col = rgb(
      0.2, 0.4, 0.7, 0.45
    ),
    
    xlab = "Original One-Year Return (%)",
    
    ylab = "Reconstructed One-Year Return (%)",
    
    main = "Independent Return Validation"
  )
  
  abline(
    a = 0,
    b = 1,
    col = "red",
    lty = 2,
    lwd = 2
  )
  
  dev.off()
}


# 21. GRAPH: DATA COVERAGE

png(
  "us_reconstruction/15_data_coverage.png",
  width = 1600,
  height = 1000,
  res = 150
)

available_counts <- sapply(
  horizons,
  function(h) {
    
    sum(
      is.finite(
        comparison[[
          paste0(h, "_yahoo")
        ]]
      )
    )
  }
)

barplot(
  available_counts,
  
  col = "steelblue",
  
  ylim = c(
    0,
    nrow(comparison) * 1.1
  ),
  
  main = "Reconstructed Return Coverage",
  
  ylab = "Number of IPOs"
)

abline(
  h = nrow(comparison),
  lty = 2,
  col = "red"
)

dev.off()


# 22. SAVE RESEARCH METADATA

capture.output(
  sessionInfo(),
  
  file =
    "us_reconstruction/16_session_information.txt"
)

writeLines(
  c(
    "Source: Yahoo Finance via quantmod",
    paste("Research cutoff:", cutoff),
    paste("Retrieval date:", Sys.Date()),
    "Entry: exact listing-day closing price",
    "Exit: last trading day before or on anniversary",
    "Maximum exit-date gap: seven calendar days",
    "Missing delisting returns are not imputed",
    "Ticker identity requires independent verification",
    "Original first-day returns remain provisional",
    "Historical Close assumed split-adjusted",
    "Adjusted Close used for total-return proxy"
  ),
  
  "us_reconstruction/17_methodology.txt"
)


# 23. FINAL RESULTS

cat("\n====================================")

cat("\nSTAGE 6B RECONSTRUCTION COMPLETED")

cat("\n====================================\n")

print(coverage)

cat("\nMATCHED RETURN COMPARISON:\n")

print(summary_results)

cat("\nRETURN DEFINITION TESTS:\n")

print(definition_tests)

cat("\nSAMPLE SENSITIVITY:\n")

print(sample_summary)

cat("\nOUTPUT FILES:\n")

print(
  list.files("us_reconstruction")
)

cat("\n====================================\n")
