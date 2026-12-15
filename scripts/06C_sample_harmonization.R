
# ============================================================
# THE ECONOMICS OF IPO ACCESS
# Author: Neel Nanavati
# Stage 6C: Sample Harmonization
# FINAL CORRECTED VERSION
# ============================================================

# 1. WORKING DIRECTORY

possible_dirs <- path.expand(c(
  "~/Downloads/IPO Research ",
  "~/Downloads/IPO Research",
  getwd()
))

valid_dirs <- possible_dirs[
  file.exists(file.path(
    possible_dirs,
    "us_reconstruction/05_quality_flags.csv"
  ))
]

if (length(valid_dirs) == 0) {
  stop("IPO Research folder not found.")
}

setwd(valid_dirs[1])

cat("Working directory:", getwd(), "\n")

dir.create(
  "harmonization",
  showWarnings = FALSE
)

set.seed(123)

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

# 3. HELPER FUNCTIONS

find_file <- function(filename) {
  
  paths <- list.files(
    ".",
    recursive = TRUE,
    full.names = TRUE
  )
  
  matches <- paths[
    basename(paths) == filename
  ]
  
  if (length(matches) == 0) {
    stop(paste("Missing file:", filename))
  }
  
  matches[1]
}

num <- function(x) {
  suppressWarnings(
    as.numeric(
      gsub(",", "", as.character(x))
    )
  )
}

parse_date <- function(x) {
  
  as.Date(
    suppressWarnings(
      parse_date_time(
        as.character(x),
        orders = c(
          "ymd",
          "dmy",
          "d b Y",
          "d B Y"
        ),
        locale = "C",
        tz = "UTC"
      )
    )
  )
}

save_csv <- function(x, filename) {
  
  write.csv(
    x,
    file.path("harmonization", filename),
    row.names = FALSE
  )
}

# 4. IMPORT IPO DATA

master <- read.csv(
  find_file("10_IPO_master_flagged.csv"),
  stringsAsFactors = FALSE
)

us <- read.csv(
  "us_reconstruction/05_quality_flags.csv",
  stringsAsFactors = FALSE
)

master$date <- parse_date(master$date)
us$date <- parse_date(us$date)

master$symbol <- trimws(master$symbol)
us$symbol <- trimws(us$symbol)

master$year <- year(master$date)

master <- subset(
  master,
  year %in% 2023:2025
)

horizons <- c(
  month1 = 1,
  month3 = 3,
  month6 = 6,
  year1 = 12
)

required_master <- c(
  "country",
  "symbol",
  "date",
  "offer_price",
  "day1",
  names(horizons)
)

required_us <- c(
  "symbol",
  "date",
  "listing_match",
  "flag_prelisting_history",
  paste0(names(horizons), "_yahoo"),
  paste0(names(horizons), "_exit")
)

stopifnot(
  all(required_master %in% names(master)),
  all(required_us %in% names(us)),
  !anyDuplicated(
    paste(master$country, master$symbol)
  ),
  !anyDuplicated(us$symbol)
)

for (v in c(
  "offer_price",
  "day1",
  names(horizons)
)) {
  master[[v]] <- num(master[[v]])
}

cat("\nIPO sample:\n")
print(table(master$country))

# ============================================================
# 5. AUTOMATIC NIFTY 50 IMPORT
# ============================================================

# Directly reads your four original NSE files.

nifty_files <- list.files(
  ".",
  pattern = "^NIFTY 50_Historical_PR.*\\.csv$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

if (length(nifty_files) == 0) {
  stop("Original Nifty 50 files not found.")
}

cat("\nNifty files found:\n")
print(nifty_files)

nifty_list <- lapply(
  nifty_files,
  function(f) {
    
    x <- read.csv(
      f,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    
    names(x) <- tolower(
      trimws(names(x))
    )
    
    stopifnot(
      all(c("date", "close") %in% names(x))
    )
    
    data.frame(
      date = parse_date(x$date),
      close = num(x$close)
    )
  }
)

nifty <- do.call(rbind, nifty_list)

# 6. IMPORT S&P 500

sp_raw <- read.csv(
  find_file("SP500.csv"),
  stringsAsFactors = FALSE
)

sp500 <- data.frame(
  date = parse_date(
    sp_raw$observation_date
  ),
  close = num(sp_raw$SP500)
)

# 7. CLEAN BENCHMARKS

clean_benchmark <- function(x) {
  
  x <- subset(
    x,
    !is.na(date) &
      is.finite(close) &
      close > 0
  )
  
  x <- x[order(x$date), ]
  
  duplicates <- duplicated(x$date)
  
  if (any(duplicates)) {
    
    groups <- split(
      x$close,
      x$date
    )
    
    conflicting <- vapply(
      groups,
      function(z) {
        length(unique(z)) > 1
      },
      logical(1)
    )
    
    if (any(conflicting)) {
      stop("Conflicting benchmark prices found.")
    }
  }
  
  x[!duplicates, ]
}

nifty <- clean_benchmark(nifty)
sp500 <- clean_benchmark(sp500)

stopifnot(
  nrow(nifty) > 900,
  nrow(sp500) > 900
)

cat("\nNifty observations:", nrow(nifty))
cat("\nS&P observations:", nrow(sp500))

cat("\nNifty observations by year:\n")
print(table(year(nifty$date)))

cat("\nS&P observations by year:\n")
print(table(year(sp500$date)))

save_csv(
  nifty,
  "Nifty50_Combined.csv"
)

save_csv(
  sp500,
  "SP500_Cleaned.csv"
)

# 8. IMPORT US ISSUE SIZE DATA

size_data <- read.csv(
  find_file(
    "USA_002_SkyIPO_Operating_2023_2025.csv"
  ),
  stringsAsFactors = FALSE
)

size_data$ipo_date <- parse_date(
  size_data$ipo_date
)

size_data$symbol <- trimws(
  size_data$symbol
)

size_data$gross_proceeds <- num(
  size_data$gross_proceeds
)

size_key <- paste(
  size_data$symbol,
  size_data$ipo_date
)

stopifnot(!anyDuplicated(size_key))

# 9. BENCHMARK RETURN FUNCTION

market_return <- function(
    benchmark,
    entry,
    exit,
    exact_exit = FALSE) {
  
  if (is.na(entry) || is.na(exit)) {
    return(NA_real_)
  }
  
  if (exit > max(benchmark$date)) {
    return(NA_real_)
  }
  
  start <- match(
    entry,
    benchmark$date
  )
  
  if (is.na(start)) {
    return(NA_real_)
  }
  
  if (exact_exit) {
    
    finish <- match(
      exit,
      benchmark$date
    )
    
    if (is.na(finish)) {
      return(NA_real_)
    }
    
  } else {
    
    finish <- findInterval(
      as.numeric(exit),
      as.numeric(benchmark$date)
    )
    
    if (finish == 0) {
      return(NA_real_)
    }
    
    if (
      as.numeric(
        exit - benchmark$date[finish]
      ) > 7
    ) {
      return(NA_real_)
    }
  }
  
  if (finish <= start) {
    return(NA_real_)
  }
  
  100 * (
    benchmark$close[finish] /
      benchmark$close[start] - 1
  )
}

# 10. CONSTRUCT HARMONIZED DATASET

rows <- list()
k <- 0

for (i in seq_len(nrow(master))) {
  
  a <- master[i, ]
  
  is_us <- a$country == "USA"
  
  benchmark <- if (is_us) {
    sp500
  } else {
    nifty
  }
  
  j <- match(
    paste(a$symbol, a$date),
    paste(us$symbol, us$date)
  )
  
  size_j <- match(
    paste(a$symbol, a$date),
    size_key
  )
  
  issue_size <- if (is_us) {
    size_data$gross_proceeds[size_j]
  } else {
    NA_real_
  }
  
  for (h in names(horizons)) {
    
    original <- a[[h]]
    
    target <- a$date %m+%
      months(horizons[[h]])
    
    original_market <- market_return(
      benchmark,
      a$date,
      target
    )
    
    reconstructed <- NA_real_
    reconstructed_market <- NA_real_
    exit_date <- as.Date(NA_character_)
    eligible <- FALSE
    
    if (!is_us) {
      
      reconstructed <- original
      
      reconstructed_market <-
        original_market
      
      eligible <- TRUE
      
    } else if (!is.na(j)) {
      
      listing_ok <- isTRUE(
        as.logical(us$listing_match[j])
      )
      
      prelisting_ok <- isFALSE(
        as.logical(
          us$flag_prelisting_history[j]
        )
      )
      
      eligible <- listing_ok &&
        prelisting_ok
      
      if (eligible) {
        
        reconstructed <- num(
          us[[
            paste0(h, "_yahoo")
          ]][j]
        )
        
        exit_date <- parse_date(
          us[[
            paste0(h, "_exit")
          ]][j]
        )
        
        reconstructed_market <-
          market_return(
            benchmark,
            a$date,
            exit_date,
            exact_exit = TRUE
          )
      }
    }
    
    k <- k + 1
    
    rows[[k]] <- data.frame(
      
      country = a$country,
      symbol = a$symbol,
      date = a$date,
      year = a$year,
      offer_price = a$offer_price,
      gross_proceeds = issue_size,
      day1 = a$day1,
      horizon = h,
      
      original_return = original,
      
      reconstructed_return =
        reconstructed,
      
      original_market =
        original_market,
      
      reconstructed_market =
        reconstructed_market,
      
      reconstructed_exit =
        exit_date,
      
      eligible = eligible
    )
  }
}

long <- do.call(rbind, rows)

# Remove mathematically invalid returns.

for (v in c(
  "original_return",
  "reconstructed_return",
  "day1"
)) {
  
  bad <- !is.finite(long[[v]]) |
    long[[v]] < -100
  
  long[[v]][bad] <- NA_real_
}

long$original_bhar <-
  long$original_return -
  long$original_market

long$reconstructed_bhar <-
  long$reconstructed_return -
  long$reconstructed_market

save_csv(
  long,
  "01_harmonized_dataset.csv"
)

cat("\nHarmonized observations:", nrow(long))

# 11. CONSTRUCT RESEARCH SAMPLES

make_sample <- function(
    data,
    source,
    minimum_price = FALSE,
    matched = FALSE) {
  
  a <- data
  
  if (minimum_price) {
    
    a <- subset(
      a,
      country == "India" |
        (
          is.finite(offer_price) &
            offer_price >= 5
        )
    )
  }
  
  if (matched) {
    
    a <- subset(
      a,
      is.finite(original_return) &
        is.finite(reconstructed_return) &
        is.finite(original_bhar) &
        is.finite(reconstructed_bhar)
    )
  }
  
  a$return <- a[[
    paste0(source, "_return")
  ]]
  
  a$bhar <- a[[
    paste0(source, "_bhar")
  ]]
  
  a
}

samples <- list(
  
  A_Original = make_sample(
    long, "original"
  ),
  
  B_Reconstructed = make_sample(
    long, "reconstructed"
  ),
  
  C_Reconstructed_USA5 = make_sample(
    long,
    "reconstructed",
    minimum_price = TRUE
  ),
  
  D1_Matched_Original = make_sample(
    long,
    "original",
    matched = TRUE
  ),
  
  D2_Matched_Reconstructed = make_sample(
    long,
    "reconstructed",
    matched = TRUE
  ),
  
  E1_Matched_USA5_Original = make_sample(
    long,
    "original",
    minimum_price = TRUE,
    matched = TRUE
  ),
  
  E2_Matched_USA5_Reconstructed = make_sample(
    long,
    "reconstructed",
    minimum_price = TRUE,
    matched = TRUE
  )
)

# 12. DESCRIPTIVE STATISTICS

describe <- function(x) {
  
  x <- x[is.finite(x)]
  
  if (length(x) == 0) {
    
    return(c(
      N = 0,
      Mean = NA,
      Median = NA,
      SD = NA,
      Positive_pct = NA
    ))
  }
  
  c(
    N = length(x),
    Mean = mean(x),
    Median = median(x),
    SD = sd(x),
    Positive_pct = 100 * mean(x > 0)
  )
}

results <- list()
k <- 0

for (s in names(samples)) {
  
  for (h in names(horizons)) {
    
    for (ct in c("India", "USA")) {
      
      a <- subset(
        samples[[s]],
        horizon == h &
          country == ct
      )
      
      for (v in c("return", "bhar")) {
        
        k <- k + 1
        
        results[[k]] <- data.frame(
          sample = s,
          horizon = h,
          country = ct,
          measure = v,
          as.list(describe(a[[v]]))
        )
      }
    }
  }
}

descriptive <- do.call(rbind, results)

save_csv(
  descriptive,
  "02_descriptive_statistics.csv"
)

save_csv(
  descriptive[, c(
    "sample",
    "horizon",
    "country",
    "measure",
    "N"
  )],
  "03_sample_coverage.csv"
)

# 13. ROBUST REGRESSION FUNCTION

extract_model <- function(
    model,
    sample,
    horizon,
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
    
    sample = sample,
    horizon = horizon,
    specification = specification,
    term = rownames(result),
    
    estimate = result[, 1],
    robust_se = result[, 2],
    p_value = result[, 4],
    
    lower_95 =
      result[, 1] -
      critical * result[, 2],
    
    upper_95 =
      result[, 1] +
      critical * result[, 2],
    
    observations = nobs(model),
    
    r_squared =
      summary(model)$r.squared,
    
    row.names = NULL
  )
}

# 14. CROSS-COUNTRY REGRESSIONS

regressions <- list()
model_objects <- list()

k <- 0

for (s in names(samples)) {
  
  for (h in names(horizons)) {
    
    a <- subset(
      samples[[s]],
      horizon == h
    )
    
    a$india <- as.integer(
      a$country == "India"
    )
    
    a$year <- factor(a$year)
    
    specifications <- list(
      
      Raw_Return =
        return ~ india + year,
      
      Market_Adjusted =
        bhar ~ india + year,
      
      Matched_Without_Day1 =
        bhar ~ india + year,
      
      With_Day1 =
        bhar ~ india + year + day1,
      
      Interaction =
        bhar ~ india * day1 + year
    )
    
    for (m in names(specifications)) {
      
      f <- specifications[[m]]
      
      variables <- all.vars(f)
      
      if (m == "Matched_Without_Day1") {
        
        variables <- unique(
          c(variables, "day1")
        )
      }
      
      b <- a[
        complete.cases(
          a[, variables, drop = FALSE]
        ),
      ]
      
      if (
        nrow(b) < 30 ||
        length(unique(b$india)) < 2 ||
        length(unique(b$year)) < 2
      ) next
      
      fit <- lm(f, data = b)
      
      k <- k + 1
      
      regressions[[k]] <- extract_model(
        fit, s, h, m
      )
      
      model_objects[[
        paste(s, h, m, sep = "_")
      ]] <- fit
    }
  }
}

regressions <- do.call(
  rbind,
  regressions
)

save_csv(
  regressions,
  "04_regression_results.csv"
)

country_effects <- subset(
  regressions,
  term == "india" &
    specification != "Interaction"
)

country_effects$adjusted_p <- ave(
  country_effects$p_value,
  country_effects$specification,
  FUN = function(p) {
    p.adjust(p, method = "holm")
  }
)

save_csv(
  country_effects,
  "05_country_effects.csv"
)

# 15. BOOTSTRAP MEDIAN DIFFERENCES

bootstrap_difference <- function(
    x, y, B = 2000) {
  
  x <- x[is.finite(x)]
  y <- y[is.finite(y)]
  
  if (
    length(x) < 10 ||
    length(y) < 10
  ) {
    
    return(c(
      difference = NA,
      lower_95 = NA,
      upper_95 = NA
    ))
  }
  
  estimates <- replicate(
    B,
    
    median(
      sample(x, length(x), replace = TRUE)
    ) -
      
      median(
        sample(y, length(y), replace = TRUE)
      )
  )
  
  c(
    difference = median(x) - median(y),
    
    lower_95 = unname(
      quantile(estimates, 0.025)
    ),
    
    upper_95 = unname(
      quantile(estimates, 0.975)
    )
  )
}

results <- list()
k <- 0

for (s in names(samples)) {
  
  for (h in names(horizons)) {
    
    a <- subset(
      samples[[s]],
      horizon == h
    )
    
    for (v in c("return", "bhar")) {
      
      x <- a[[v]][a$country == "India"]
      y <- a[[v]][a$country == "USA"]
      
      k <- k + 1
      
      results[[k]] <- data.frame(
        sample = s,
        horizon = h,
        measure = v,
        as.list(
          bootstrap_difference(x, y)
        )
      )
    }
  }
}

median_results <- do.call(rbind, results)

save_csv(
  median_results,
  "06_median_differences.csv"
)

# 16. PAIRED RECONSTRUCTION TESTS

results <- list()
k <- 0

for (h in names(horizons)) {
  
  for (restricted in c(FALSE, TRUE)) {
    
    a <- subset(
      long,
      country == "USA" &
        horizon == h &
        is.finite(original_return) &
        is.finite(reconstructed_return)
    )
    
    if (restricted) {
      a <- subset(a, offer_price >= 5)
    }
    
    if (nrow(a) < 10) next
    
    difference <-
      a$reconstructed_return -
      a$original_return
    
    test <- tryCatch(
      t.test(difference),
      error = function(e) NULL
    )
    
    k <- k + 1
    
    results[[k]] <- data.frame(
      
      horizon = h,
      USA5 = restricted,
      observations = nrow(a),
      
      original_mean =
        mean(a$original_return),
      
      reconstructed_mean =
        mean(a$reconstructed_return),
      
      original_median =
        median(a$original_return),
      
      reconstructed_median =
        median(a$reconstructed_return),
      
      mean_change = mean(difference),
      
      median_change = median(difference),
      
      lower_95 = if (is.null(test)) {
        NA_real_
      } else {
        test$conf.int[1]
      },
      
      upper_95 = if (is.null(test)) {
        NA_real_
      } else {
        test$conf.int[2]
      },
      
      p_value = if (is.null(test)) {
        NA_real_
      } else {
        test$p.value
      }
    )
  }
}

paired_results <- do.call(rbind, results)

paired_results$adjusted_p <- p.adjust(
  paired_results$p_value,
  method = "holm"
)

save_csv(
  paired_results,
  "07_paired_reconstruction_tests.csv"
)

# 17. OFFER PRICE AND ISSUE SIZE GROUPS

us_long <- subset(
  long,
  country == "USA"
)

us_long$price_group <- cut(
  us_long$offer_price,
  breaks = c(0, 5, 10, 20, Inf),
  right = FALSE,
  labels = c(
    "Below $5",
    "$5-$10",
    "$10-$20",
    "$20+"
  )
)

us_long$size_group <- cut(
  us_long$gross_proceeds / 1e6,
  breaks = c(0, 10, 25, 50, 100, Inf),
  labels = c(
    "Up to $10M",
    "$10M-$25M",
    "$25M-$50M",
    "$50M-$100M",
    "Above $100M"
  )
)

group_summary <- function(
    data,
    group_variable) {
  
  results <- list()
  k <- 0
  
  for (h in names(horizons)) {
    
    for (g in levels(data[[group_variable]])) {
      
      a <- data[
        which(
          data$horizon == h &
            data[[group_variable]] == g
        ),
      ]
      
      k <- k + 1
      
      results[[k]] <- data.frame(
        
        horizon = h,
        group = g,
        total_IPOs = nrow(a),
        
        as.list(
          describe(a$reconstructed_return)
        )
      )
    }
  }
  
  do.call(rbind, results)
}

price_results <- group_summary(
  us_long,
  "price_group"
)

size_results <- group_summary(
  us_long,
  "size_group"
)

save_csv(
  price_results,
  "08_offer_price_groups.csv"
)

save_csv(
  size_results,
  "09_issue_size_groups.csv"
)

# 18. US CHARACTERISTIC REGRESSIONS

results <- list()
k <- 0

for (h in names(horizons)) {
  
  a <- subset(
    us_long,
    horizon == h &
      is.finite(reconstructed_bhar) &
      is.finite(gross_proceeds) &
      gross_proceeds > 0 &
      is.finite(offer_price) &
      offer_price > 0
  )
  
  if (
    nrow(a) < 30 ||
    length(unique(a$year)) < 2
  ) next
  
  a$log_size <- log(a$gross_proceeds)
  
  a$low_price <- as.integer(
    a$offer_price < 5
  )
  
  a$year <- factor(a$year)
  
  if (length(unique(a$low_price)) < 2) {
    next
  }
  
  fit <- lm(
    reconstructed_bhar ~
      low_price + log_size + year,
    data = a
  )
  
  k <- k + 1
  
  results[[k]] <- extract_model(
    fit,
    "USA_Reconstructed",
    h,
    "Size_and_Price"
  )
  
  model_objects[[
    paste0("USA_Size_Price_", h)
  ]] <- fit
}

if (length(results) > 0) {
  
  us_models <- do.call(rbind, results)
  
  us_models$adjusted_p <- p.adjust(
    us_models$p_value,
    method = "holm"
  )
  
} else {
  
  us_models <- data.frame(
    status = "Insufficient valid observations"
  )
}

save_csv(
  us_models,
  "10_US_characteristic_regressions.csv"
)

# 19. WINSORIZATION ROBUSTNESS

winsorize <- function(x) {
  
  bounds <- quantile(
    x,
    c(0.01, 0.99),
    na.rm = TRUE
  )
  
  pmax(
    bounds[1],
    pmin(bounds[2], x)
  )
}

results <- list()
k <- 0

for (s in c(
  "B_Reconstructed",
  "C_Reconstructed_USA5"
)) {
  
  for (h in names(horizons)) {
    
    a <- subset(
      samples[[s]],
      horizon == h &
        is.finite(bhar)
    )
    
    a$india <- as.integer(
      a$country == "India"
    )
    
    a$year <- factor(a$year)
    
    if (
      nrow(a) < 30 ||
      length(unique(a$india)) < 2 ||
      length(unique(a$year)) < 2
    ) next
    
    a$winsor_bhar <- ave(
      a$bhar,
      a$country,
      FUN = winsorize
    )
    
    fit1 <- lm(
      bhar ~ india + year,
      data = a
    )
    
    fit2 <- lm(
      winsor_bhar ~ india + year,
      data = a
    )
    
    k <- k + 1
    
    results[[k]] <- extract_model(
      fit1, s, h, "Original"
    )
    
    k <- k + 1
    
    results[[k]] <- extract_model(
      fit2, s, h, "Winsorized_1_99"
    )
  }
}

robustness <- do.call(rbind, results)

save_csv(
  robustness,
  "11_robustness_checks.csv"
)

# 20. AFTERMARKET CORRELATIONS

results <- list()
k <- 0

for (s in c(
  "B_Reconstructed",
  "C_Reconstructed_USA5"
)) {
  
  for (h in names(horizons)) {
    
    for (ct in c("India", "USA")) {
      
      a <- subset(
        samples[[s]],
        horizon == h &
          country == ct &
          is.finite(day1) &
          is.finite(bhar)
      )
      
      if (nrow(a) < 10) next
      
      if (
        sd(a$day1) == 0 ||
        sd(a$bhar) == 0
      ) next
      
      test <- cor.test(
        a$day1,
        a$bhar,
        method = "spearman",
        exact = FALSE
      )
      
      k <- k + 1
      
      results[[k]] <- data.frame(
        
        sample = s,
        country = ct,
        horizon = h,
        observations = nrow(a),
        
        correlation =
          unname(test$estimate),
        
        p_value = test$p.value
      )
    }
  }
}

correlations <- do.call(rbind, results)

correlations$adjusted_p <- p.adjust(
  correlations$p_value,
  method = "holm"
)

save_csv(
  correlations,
  "12_aftermarket_correlations.csv"
)

# 21. MISSINGNESS AND SELECTION BIAS

safe_median <- function(x) {
  
  x <- x[is.finite(x)]
  
  if (length(x) == 0) {
    return(NA_real_)
  }
  
  median(x)
}

results <- list()
k <- 0

for (h in names(horizons)) {
  
  a <- subset(
    us_long,
    horizon == h
  )
  
  a$available <- is.finite(
    a$reconstructed_return
  )
  
  for (g in c(TRUE, FALSE)) {
    
    b <- a[a$available == g, ]
    
    k <- k + 1
    
    results[[k]] <- data.frame(
      
      horizon = h,
      
      reconstructed_available = g,
      
      observations = nrow(b),
      
      median_offer_price =
        safe_median(b$offer_price),
      
      median_issue_size =
        safe_median(b$gross_proceeds),
      
      original_median_return =
        safe_median(b$original_return),
      
      low_price_pct = 100 * mean(
        b$offer_price < 5,
        na.rm = TRUE
      )
    )
  }
}

missingness <- do.call(rbind, results)

save_csv(
  missingness,
  "13_selection_bias.csv"
)

# 22. BALANCED FOUR-HORIZON SAMPLE

results <- list()
k <- 0

for (s in c(
  "B_Reconstructed",
  "C_Reconstructed_USA5"
)) {
  
  a <- subset(
    samples[[s]],
    is.finite(bhar)
  )
  
  ids <- paste(a$country, a$symbol)
  
  counts <- table(ids)
  
  complete_ids <- names(counts)[
    counts == 4
  ]
  
  b <- a[ids %in% complete_ids, ]
  
  for (h in names(horizons)) {
    
    for (ct in c("India", "USA")) {
      
      d <- subset(
        b,
        horizon == h &
          country == ct
      )
      
      k <- k + 1
      
      results[[k]] <- data.frame(
        
        sample = s,
        horizon = h,
        country = ct,
        
        as.list(describe(d$bhar))
      )
    }
  }
}

balanced <- do.call(rbind, results)

save_csv(
  balanced,
  "14_balanced_sample.csv"
)

# 23. FINAL MASTER DATASET

final_master <- master

for (h in names(horizons)) {
  
  a <- subset(
    long,
    horizon == h
  )
  
  j <- match(
    
    paste(
      final_master$country,
      final_master$symbol
    ),
    
    paste(
      a$country,
      a$symbol
    )
  )
  
  final_master[[
    paste0(h, "_reconstructed")
  ]] <- a$reconstructed_return[j]
  
  final_master[[
    paste0(h, "_bhar")
  ]] <- a$reconstructed_bhar[j]
  
  final_master[[
    paste0(h, "_exit")
  ]] <- a$reconstructed_exit[j]
}

save_csv(
  final_master,
  "15_master_harmonized.csv"
)

# 24. CHART FUNCTION

plot_medians <- function(
    sample_names,
    metric,
    filename,
    heading) {
  
  series <- list()
  
  for (s in sample_names) {
    
    for (ct in c("India", "USA")) {
      
      a <- descriptive[
        descriptive$sample == s &
          descriptive$country == ct &
          descriptive$measure == metric,
      ]
      
      series[[
        paste(s, ct)
      ]] <- a$Median[
        match(
          names(horizons),
          a$horizon
        )
      ]
    }
  }
  
  values <- do.call(rbind, series)
  
  if (!any(is.finite(values))) {
    return(invisible(NULL))
  }
  
  png(
    file.path("harmonization", filename),
    width = 1800,
    height = 1100,
    res = 150
  )
  
  par(mar = c(5, 5, 7, 2))
  
  barplot(
    values,
    beside = TRUE,
    
    col = c(
      "steelblue",
      "darkorange",
      "skyblue",
      "firebrick"
    ),
    
    names.arg = c(
      "1 Month",
      "3 Months",
      "6 Months",
      "1 Year"
    ),
    
    main = heading,
    ylab = "Median Return (%)",
    
    ylim = range(
      c(0, values),
      na.rm = TRUE
    ) * 1.2
  )
  
  legend(
    "top",
    legend = rownames(values),
    fill = c(
      "steelblue",
      "darkorange",
      "skyblue",
      "firebrick"
    )[seq_len(nrow(values))],
    bty = "n",
    cex = 0.65,
    xpd = TRUE
  )
  
  abline(h = 0, lty = 2)
  
  dev.off()
}

# 25. GENERATE COMPARISON CHARTS

plot_medians(
  c(
    "A_Original",
    "B_Reconstructed"
  ),
  "return",
  "16_original_vs_reconstructed.png",
  "Original vs Reconstructed IPO Returns"
)

plot_medians(
  c(
    "B_Reconstructed",
    "C_Reconstructed_USA5"
  ),
  "bhar",
  "17_market_adjusted_comparison.png",
  "Market-Adjusted IPO Returns"
)

plot_medians(
  c(
    "D1_Matched_Original",
    "D2_Matched_Reconstructed"
  ),
  "return",
  "18_matched_sample_comparison.png",
  "Matched Sample Comparison"
)

# 26. GROUP CHARTS

plot_groups <- function(
    data,
    filename,
    heading) {
  
  a <- subset(
    data,
    horizon == "year1"
  )
  
  if (!any(is.finite(a$Median))) {
    return(invisible(NULL))
  }
  
  png(
    file.path("harmonization", filename),
    width = 1600,
    height = 1000,
    res = 150
  )
  
  par(mar = c(6, 5, 4, 2))
  
  barplot(
    a$Median,
    names.arg = a$group,
    col = "steelblue",
    main = heading,
    ylab = "Median One-Year Return (%)",
    cex.names = 0.8
  )
  
  abline(h = 0, lty = 2)
  
  dev.off()
}

plot_groups(
  price_results,
  "19_offer_price_effect.png",
  "US IPO Returns by Offer Price"
)

plot_groups(
  size_results,
  "20_issue_size_effect.png",
  "US IPO Returns by Issue Size"
)

# 27. SAVE MODEL OBJECTS

saveRDS(
  model_objects,
  "harmonization/21_model_objects.rds"
)

capture.output(
  sessionInfo(),
  file =
    "harmonization/22_session_information.txt"
)

# 28. METHODOLOGY

writeLines(
  c(
    
    "Stage 6C: Sample Harmonization",
    
    "Original NSE benchmark files combined directly.",
    
    "Original IPO returns preserved.",
    
    "US reconstructed returns use exact listing matches.",
    
    "Prelisting histories excluded.",
    
    "US benchmark returns use reconstructed exit dates.",
    
    "Original and Indian exit dates remain approximations.",
    
    "US minimum offer price restriction: $5.",
    
    "The $5 restriction is not full Ritter eligibility.",
    
    "Missing delisting returns are not imputed.",
    
    "First-day returns remain provisional.",
    
    "Issue size analysis is within the US sample.",
    
    "HC3 heteroskedasticity-robust standard errors.",
    
    "Bootstrap replications: 2000.",
    
    "Holm correction within country-effect model specifications.",
    
    "Regressions are associational, not causal.",
    
    "Overlapping holding periods may affect inference.",
    
    "Benchmark adjustments use broad price indices.",
    
    "Corporate-action and ticker identity limitations remain."
    
  ),
  
  "harmonization/23_methodology.txt"
)

# 29. FINAL RESULTS

cat("\n====================================\n")

cat("STAGE 6C COMPLETED SUCCESSFULLY\n")

cat("====================================\n")

cat("\nONE-YEAR RAW RETURNS:\n")

print(
  subset(
    descriptive,
    horizon == "year1" &
      measure == "return"
  )
)

cat("\nONE-YEAR MARKET-ADJUSTED RETURNS:\n")

print(
  subset(
    descriptive,
    horizon == "year1" &
      measure == "bhar"
  )
)

cat("\nCOUNTRY REGRESSION EFFECTS:\n")

print(
  subset(
    country_effects,
    specification == "Market_Adjusted"
  )
)

cat("\nUS OFFER PRICE GROUPS:\n")

print(
  subset(
    price_results,
    horizon == "year1"
  )
)

cat("\nUS ISSUE SIZE GROUPS:\n")

print(
  subset(
    size_results,
    horizon == "year1"
  )
)

cat("\nOUTPUT FILES:\n")

print(list.files("harmonization"))

cat(
  "\nTotal files:",
  length(list.files("harmonization")),
  "\n"
)

cat(
  "\nOutput folder:",
  file.path(getwd(), "harmonization"),
  "\n"
)

cat("\n====================================\n")

