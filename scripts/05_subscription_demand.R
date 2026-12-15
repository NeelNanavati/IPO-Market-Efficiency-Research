
# ============================================================
# THE ECONOMICS OF IPO ACCESS
# Author: Neel Nanavati
# Stage 5: Subscription Demand and Behavioral Finance
# Indian Mainboard IPOs, 2023-2025
# ============================================================


# 1. WORKING DIRECTORY

possible_dirs <- c(
  getwd(),
  "~/Downloads/IPO Research",
  "~/Downloads/IPO Research "
)

possible_dirs <- path.expand(possible_dirs)

valid_dirs <- possible_dirs[
  file.exists(
    file.path(possible_dirs, "ipos.csv")
  )
]

if (length(valid_dirs) == 0) {
  
  stop(
    "ipos.csv not found. Place it inside your IPO Research folder."
  )
}

setwd(valid_dirs[1])

india_path <- "ipos.csv"

dir.create("subscription", showWarnings = FALSE)

set.seed(123)

cat("Working directory:", getwd(), "\n")


# 2. PACKAGES

packages <- c(
  "sandwich",
  "lmtest",
  "quantreg"
)

for (p in packages) {
  
  if (!requireNamespace(p, quietly = TRUE)) {
    
    install.packages(
      p,
      repos = "https://cloud.r-project.org"
    )
  }
}

library(sandwich)
library(lmtest)
library(quantreg)


# 3. IMPORT DATA

india <- read.csv(
  india_path,
  stringsAsFactors = FALSE
)

required <- c(
  "symbol",
  "company_name",
  "listing_year",
  "listing_day_close_gain_pct",
  "sub_retail_x",
  "sub_qib_x",
  "sub_nii_x",
  "sub_total_x_allexch",
  "total_issue_size_cr",
  "pe_post",
  "revenue_growth_pct",
  "pat_margin_pct",
  "kpi_roe",
  "kpi_debt_equity",
  "ofs_pct_of_issue",
  "ret_1m_vs_listclose_pct",
  "ret_3m_vs_listclose_pct",
  "ret_6m_vs_listclose_pct",
  "ret_1y_vs_listclose_pct",
  "sub_is_final",
  "sub_suspect"
)

missing_columns <- setdiff(
  required,
  names(india)
)

if (length(missing_columns) > 0) {
  
  stop(
    paste(
      "Missing columns:",
      paste(missing_columns, collapse = ", ")
    )
  )
}


# 4. CLEAN NUMERIC VARIABLES

numeric_columns <- setdiff(
  required,
  c(
    "symbol",
    "company_name",
    "sub_is_final",
    "sub_suspect"
  )
)

for (v in numeric_columns) {
  
  india[[v]] <- suppressWarnings(
    as.numeric(
      gsub(
        ",", "",
        as.character(india[[v]])
      )
    )
  )
  
  india[[v]][!is.finite(india[[v]])] <- NA
}

india <- subset(
  india,
  listing_year %in% 2023:2025
)

stopifnot(!anyDuplicated(india$symbol))

cat("Initial IPO observations:", nrow(india), "\n")


# 5. VARIABLE CONSTRUCTION

india$day1 <- india$listing_day_close_gain_pct

india$month1 <- india$ret_1m_vs_listclose_pct
india$month3 <- india$ret_3m_vs_listclose_pct
india$month6 <- india$ret_6m_vs_listclose_pct
india$year1 <- india$ret_1y_vs_listclose_pct

india$retail <- india$sub_retail_x
india$qib <- india$sub_qib_x
india$nii <- india$sub_nii_x
india$total <- india$sub_total_x_allexch

india$year <- factor(india$listing_year)

for (v in c(
  "day1", "month1", "month3",
  "month6", "year1"
)) {
  
  india[[v]][
    !is.finite(india[[v]]) |
      india[[v]] < -100
  ] <- NA
}

india$positive <- ifelse(
  is.finite(india$day1),
  as.integer(india$day1 > 0),
  NA_integer_
)


# 6. LOG TRANSFORMATIONS

safe_log1p <- function(x) {
  
  result <- rep(NA_real_, length(x))
  
  valid <- is.finite(x) & x >= 0
  
  result[valid] <- log1p(x[valid])
  
  result
}

safe_log <- function(x) {
  
  result <- rep(NA_real_, length(x))
  
  valid <- is.finite(x) & x > 0
  
  result[valid] <- log(x[valid])
  
  result
}

india$log_retail <- safe_log1p(india$retail)
india$log_qib <- safe_log1p(india$qib)
india$log_nii <- safe_log1p(india$nii)
india$log_total <- safe_log1p(india$total)

india$log_size <- safe_log(
  india$total_issue_size_cr
)

india$log_pe <- safe_log(
  india$pe_post
)


# 7. SUBSCRIPTION QUALITY

india$final_verified <- tolower(
  trimws(as.character(india$sub_is_final))
) %in% c("true", "1", "yes", "t")

india$non_suspect <- tolower(
  trimws(as.character(india$sub_suspect))
) %in% c("false", "0", "no", "f")

all_india <- india

india <- subset(
  india,
  final_verified &
    non_suspect &
    is.finite(day1)
)

if (nrow(india) < 30) {
  
  stop("Insufficient verified IPO observations.")
}

cat(
  "Verified IPO observations:",
  nrow(india), "\n"
)


# 8. DATA COVERAGE

variables <- c(
  "day1",
  "retail",
  "qib",
  "nii",
  "total",
  "month1",
  "month3",
  "month6",
  "year1",
  "total_issue_size_cr",
  "pe_post",
  "revenue_growth_pct",
  "pat_margin_pct",
  "kpi_roe",
  "kpi_debt_equity",
  "ofs_pct_of_issue"
)

coverage <- data.frame(
  variable = variables,
  
  available = sapply(
    india[variables],
    function(x) sum(is.finite(x))
  ),
  
  missing = sapply(
    india[variables],
    function(x) sum(!is.finite(x))
  )
)

write.csv(
  coverage,
  "subscription/01_data_coverage.csv",
  row.names = FALSE
)

print(coverage)


# 9. DESCRIPTIVE STATISTICS

describe <- function(x) {
  
  x <- x[is.finite(x)]
  
  labels <- c(
    "N", "Mean", "Median", "SD",
    "Min", "Max", "Positive_pct"
  )
  
  if (length(x) == 0) {
    
    return(
      setNames(
        rep(NA_real_, 7),
        labels
      )
    )
  }
  
  c(
    N = length(x),
    Mean = mean(x),
    Median = median(x),
    SD = sd(x),
    Min = min(x),
    Max = max(x),
    Positive_pct = 100 * mean(x > 0)
  )
}

descriptive <- t(
  sapply(india[variables], describe)
)

write.csv(
  descriptive,
  "subscription/02_descriptive_statistics.csv"
)

print(descriptive)


# 10. CORRELATION MATRIX

cor_variables <- c(
  "day1",
  "log_retail",
  "log_qib",
  "log_nii",
  "log_total",
  "log_size",
  "month1",
  "month3",
  "month6",
  "year1"
)

correlation <- cor(
  india[cor_variables],
  use = "pairwise.complete.obs",
  method = "spearman"
)

write.csv(
  correlation,
  "subscription/03_correlation_matrix.csv"
)

print(round(correlation, 3))


# 11. SUBSCRIPTION CORRELATION TESTS

cor_tests <- data.frame()

for (v in c(
  "log_retail",
  "log_qib",
  "log_nii",
  "log_total"
)) {
  
  valid <- complete.cases(
    india[, c(v, "day1")]
  )
  
  if (sum(valid) < 10) next
  
  test <- cor.test(
    india[[v]][valid],
    india$day1[valid],
    method = "spearman",
    exact = FALSE
  )
  
  cor_tests <- rbind(
    cor_tests,
    data.frame(
      variable = v,
      observations = sum(valid),
      correlation = unname(test$estimate),
      p_value = test$p.value
    )
  )
}

cor_tests$adjusted_p <- p.adjust(
  cor_tests$p_value,
  method = "holm"
)

write.csv(
  cor_tests,
  "subscription/04_correlation_tests.csv",
  row.names = FALSE
)

print(cor_tests)


# 12. COMMON REGRESSION SAMPLE

core_variables <- c(
  "day1",
  "log_retail",
  "log_qib",
  "log_nii",
  "log_size",
  "year"
)

common <- india[
  complete.cases(
    india[, core_variables]
  ),
]

if (nrow(common) < 30) {
  
  stop("Insufficient complete regression observations.")
}

cat(
  "Common regression sample:",
  nrow(common), "\n"
)


# 13. REGRESSION MODELS

models <- list(
  
  Year_Only = lm(
    day1 ~ year,
    data = common
  ),
  
  Retail = lm(
    day1 ~ log_retail + year,
    data = common
  ),
  
  Institutional = lm(
    day1 ~ log_qib + year,
    data = common
  ),
  
  NonInstitutional = lm(
    day1 ~ log_nii + year,
    data = common
  ),
  
  Total = lm(
    day1 ~ log_total + year,
    data = common
  ),
  
  Joint = lm(
    day1 ~ log_retail +
      log_qib +
      log_nii +
      year,
    data = common
  ),
  
  Size_Control = lm(
    day1 ~ log_retail +
      log_qib +
      log_nii +
      log_size +
      year,
    data = common
  )
)


# 14. FUNDAMENTAL CONTROLS

fundamental_variables <- c(
  core_variables,
  "revenue_growth_pct",
  "pat_margin_pct",
  "ofs_pct_of_issue"
)

fund <- india[
  complete.cases(
    india[, fundamental_variables]
  ),
]

if (nrow(fund) >= 40) {
  
  models$Fundamental_Matched <- lm(
    day1 ~ log_retail +
      log_qib +
      log_nii +
      log_size +
      year,
    data = fund
  )
  
  models$Fundamental_Control <- lm(
    day1 ~ log_retail +
      log_qib +
      log_nii +
      log_size +
      revenue_growth_pct +
      pat_margin_pct +
      ofs_pct_of_issue +
      year,
    data = fund
  )
}


# 15. VALUATION CONTROLS

valuation_variables <- c(
  fundamental_variables,
  "log_pe",
  "kpi_roe",
  "kpi_debt_equity"
)

valuation <- india[
  complete.cases(
    india[, valuation_variables]
  ),
]

if (nrow(valuation) >= 50) {
  
  models$Valuation_Matched <- lm(
    day1 ~ log_retail +
      log_qib +
      log_nii +
      log_size +
      revenue_growth_pct +
      pat_margin_pct +
      ofs_pct_of_issue +
      year,
    data = valuation
  )
  
  models$Valuation_Control <- lm(
    day1 ~ log_retail +
      log_qib +
      log_nii +
      log_size +
      revenue_growth_pct +
      pat_margin_pct +
      ofs_pct_of_issue +
      log_pe +
      kpi_roe +
      kpi_debt_equity +
      year,
    data = valuation
  )
}


# 16. ROBUST STANDARD ERRORS

extract_model <- function(model, name) {
  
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
    model = name,
    term = rownames(result),
    estimate = result[, 1],
    robust_se = result[, 2],
    p_value = result[, 4],
    
    lower_95 = result[, 1] -
      critical * result[, 2],
    
    upper_95 = result[, 1] +
      critical * result[, 2],
    
    observations = nobs(model),
    row.names = NULL
  )
}

regression_results <- do.call(
  rbind,
  lapply(names(models), function(n) {
    
    extract_model(models[[n]], n)
  })
)

write.csv(
  regression_results,
  "subscription/05_regression_results.csv",
  row.names = FALSE
)

print(regression_results)


# 17. MODEL FIT

model_fit <- do.call(
  rbind,
  lapply(names(models), function(n) {
    
    m <- models[[n]]
    
    data.frame(
      model = n,
      observations = nobs(m),
      
      r_squared =
        summary(m)$r.squared,
      
      adjusted_r_squared =
        summary(m)$adj.r.squared,
      
      RMSE = sqrt(
        mean(residuals(m)^2)
      ),
      
      AIC = AIC(m),
      BIC = BIC(m)
    )
  })
)

write.csv(
  model_fit,
  "subscription/06_model_fit.csv",
  row.names = FALSE
)

print(model_fit)


# 18. COMMON-SAMPLE COMPARISON

common_models <- list(
  
  Retail = lm(
    day1 ~ log_retail + log_size + year,
    data = common
  ),
  
  QIB = lm(
    day1 ~ log_qib + log_size + year,
    data = common
  ),
  
  NII = lm(
    day1 ~ log_nii + log_size + year,
    data = common
  )
)

common_fit <- do.call(
  rbind,
  lapply(names(common_models), function(n) {
    
    m <- common_models[[n]]
    
    data.frame(
      model = n,
      observations = nobs(m),
      
      adjusted_r_squared =
        summary(m)$adj.r.squared,
      
      RMSE = sqrt(
        mean(residuals(m)^2)
      )
    )
  })
)

write.csv(
  common_fit,
  "subscription/07_common_sample_comparison.csv",
  row.names = FALSE
)

print(common_fit)


# 19. MULTICOLLINEARITY

demand_vars <- c(
  "log_retail",
  "log_qib",
  "log_nii"
)

X <- model.matrix(
  models$Size_Control
)

X <- X[
  , colnames(X) != "(Intercept)",
  drop = FALSE
]

vif_results <- do.call(
  rbind,
  lapply(seq_len(ncol(X)), function(j) {
    
    fit <- lm(
      X[, j] ~ X[, -j, drop = FALSE]
    )
    
    data.frame(
      variable = colnames(X)[j],
      
      VIF = 1 / (
        1 - summary(fit)$r.squared
      )
    )
  })
)

write.csv(
  vif_results,
  "subscription/08_multicollinearity.csv",
  row.names = FALSE
)

print(vif_results)


# 20. LOGISTIC REGRESSION

logit <- glm(
  positive ~ log_retail +
    log_qib +
    log_nii +
    log_size +
    year,
  data = common,
  family = binomial()
)

logit_test <- coeftest(
  logit,
  vcov. = vcovHC(
    logit,
    type = "HC0"
  )
)

logit_results <- data.frame(
  term = rownames(logit_test),
  coefficient = logit_test[, 1],
  robust_se = logit_test[, 2],
  odds_ratio = exp(logit_test[, 1]),
  p_value = logit_test[, 4],
  
  lower_OR = exp(
    logit_test[, 1] -
      1.96 * logit_test[, 2]
  ),
  
  upper_OR = exp(
    logit_test[, 1] +
      1.96 * logit_test[, 2]
  ),
  
  row.names = NULL
)

write.csv(
  logit_results,
  "subscription/09_logistic_regression.csv",
  row.names = FALSE
)

print(logit_results)


# 21. QUANTILE REGRESSION

quantile_results <- data.frame()

quantile_models <- list()

for (tau in c(0.25, 0.50, 0.75)) {
  
  fit <- rq(
    day1 ~ log_retail +
      log_qib +
      log_nii +
      log_size +
      year,
    tau = tau,
    data = common
  )
  
  result <- summary(
    fit,
    se = "boot",
    R = 2000
  )$coefficients
  
  quantile_models[[as.character(tau)]] <- fit
  
  quantile_results <- rbind(
    quantile_results,
    data.frame(
      quantile = tau,
      term = rownames(result),
      estimate = result[, 1],
      standard_error = result[, 2],
      p_value = result[, 4],
      
      lower_95 = result[, 1] -
        1.96 * result[, 2],
      
      upper_95 = result[, 1] +
        1.96 * result[, 2],
      
      observations = nrow(common),
      row.names = NULL
    )
  )
}

write.csv(
  quantile_results,
  "subscription/10_quantile_regression.csv",
  row.names = FALSE
)


# 22. SUBSCRIPTION GROUPS

india$retail_group <- cut(
  india$retail,
  breaks = c(0, 1, 5, 10, 25, 50, Inf),
  include.lowest = TRUE,
  labels = c(
    "Up to 1x",
    "1-5x",
    "5-10x",
    "10-25x",
    "25-50x",
    "Above 50x"
  )
)

group_summary <- data.frame()

for (g in levels(india$retail_group)) {
  
  a <- subset(
    india,
    retail_group == g &
      is.finite(day1)
  )
  
  if (nrow(a) == 0) next
  
  group_summary <- rbind(
    group_summary,
    data.frame(
      subscription_group = g,
      observations = nrow(a),
      mean_return = mean(a$day1),
      median_return = median(a$day1),
      positive_pct = 100 * mean(a$day1 > 0)
    )
  )
}

write.csv(
  group_summary,
  "subscription/11_subscription_groups.csv",
  row.names = FALSE
)

print(group_summary)


# 23. AFTERMARKET REGRESSIONS

aftermarket_results <- data.frame()

aftermarket_models <- list()

horizons <- c(
  "month1", "month3", "month6", "year1"
)

for (h in horizons) {
  
  a <- common[
    is.finite(common[[h]]),
  ]
  
  if (nrow(a) < 30) next
  
  f1 <- reformulate(
    c(
      "log_retail",
      "log_qib",
      "log_nii",
      "log_size",
      "year"
    ),
    response = h
  )
  
  f2 <- reformulate(
    c(
      "log_retail",
      "log_qib",
      "log_nii",
      "log_size",
      "day1",
      "year"
    ),
    response = h
  )
  
  a1 <- lm(f1, data = a)
  a2 <- lm(f2, data = a)
  
  n1 <- paste(h, "Demand", sep = "_")
  n2 <- paste(h, "Day1_Control", sep = "_")
  
  aftermarket_models[[n1]] <- a1
  aftermarket_models[[n2]] <- a2
  
  aftermarket_results <- rbind(
    aftermarket_results,
    extract_model(a1, n1),
    extract_model(a2, n2)
  )
}

if (nrow(aftermarket_results) > 0) {
  
  target <- aftermarket_results$term %in%
    demand_vars
  
  aftermarket_results$adjusted_p <- NA_real_
  
  aftermarket_results$adjusted_p[target] <-
    p.adjust(
      aftermarket_results$p_value[target],
      method = "holm"
    )
}

write.csv(
  aftermarket_results,
  "subscription/12_aftermarket_regressions.csv",
  row.names = FALSE
)


# 24. ALLOCATION PROXY

# Inverse subscription is a share-fill proxy,
# NOT an individual allotment probability.

india$share_fill <- NA_real_

valid <- is.finite(india$retail) &
  india$retail > 0

india$share_fill[valid] <- pmin(
  1,
  1 / india$retail[valid]
)

india$allocation_adjusted_return <-
  india$share_fill * india$day1

allocation <- india[, c(
  "symbol",
  "company_name",
  "listing_year",
  "retail",
  "day1",
  "share_fill",
  "allocation_adjusted_return"
)]

write.csv(
  allocation,
  "subscription/13_allocation_proxy.csv",
  row.names = FALSE
)


# 25. ALLOCATION SUMMARY

allocation_valid <- subset(
  india,
  is.finite(allocation_adjusted_return)
)

allocation_summary <- data.frame(
  
  observations = nrow(allocation_valid),
  
  mean_listing_return =
    mean(allocation_valid$day1),
  
  median_listing_return =
    median(allocation_valid$day1),
  
  mean_share_fill_pct =
    100 * mean(allocation_valid$share_fill),
  
  median_share_fill_pct =
    100 * median(allocation_valid$share_fill),
  
  mean_adjusted_return =
    mean(
      allocation_valid$allocation_adjusted_return
    ),
  
  median_adjusted_return =
    median(
      allocation_valid$allocation_adjusted_return
    ),
  
  positive_adjusted_pct =
    100 * mean(
      allocation_valid$allocation_adjusted_return > 0
    )
)

write.csv(
  allocation_summary,
  "subscription/14_allocation_summary.csv",
  row.names = FALSE
)

print(allocation_summary)


# 26. ROBUSTNESS CHECKS

winsorize <- function(x, p = 0.01) {
  
  limits <- quantile(
    x,
    probs = c(p, 1 - p),
    na.rm = TRUE
  )
  
  pmax(
    limits[1],
    pmin(x, limits[2])
  )
}

common$day1_winsorized <- winsorize(
  common$day1
)

robust_original <- models$Size_Control

robust_winsorized <- lm(
  day1_winsorized ~ log_retail +
    log_qib +
    log_nii +
    log_size +
    year,
  data = common
)

robust_trimmed <- lm(
  day1 ~ log_retail +
    log_qib +
    log_nii +
    log_size +
    year,
  data = subset(
    common,
    abs(day1) <= 100
  )
)

robustness_models <- list(
  Original = robust_original,
  Winsorized_1_99 = robust_winsorized,
  Excluding_Extremes = robust_trimmed
)

unverified <- subset(
  all_india,
  non_suspect
)

unverified <- unverified[
  complete.cases(
    unverified[, core_variables]
  ),
]

if (nrow(unverified) >= 30) {
  
  robustness_models$Including_Unverified <- lm(
    day1 ~ log_retail +
      log_qib +
      log_nii +
      log_size +
      year,
    data = unverified
  )
}

robustness <- do.call(
  rbind,
  lapply(
    names(robustness_models),
    function(n) {
      
      extract_model(
        robustness_models[[n]], n
      )
    }
  )
)

write.csv(
  robustness,
  "subscription/15_robustness_checks.csv",
  row.names = FALSE
)


# 27. GRAPH: RETAIL DEMAND

png(
  "subscription/16_retail_demand.png",
  width = 1600,
  height = 1000,
  res = 150
)

plot(
  common$log_retail,
  common$day1,
  pch = 19,
  col = adjustcolor("darkorange", 0.5),
  xlab = "Log(1 + Retail Subscription)",
  ylab = "Listing-Day Return (%)",
  main = "Retail Demand and IPO Listing Gains"
)

abline(
  lm(day1 ~ log_retail, data = common),
  col = "red",
  lwd = 2
)

abline(h = 0, lty = 2)

dev.off()


# 28. GRAPH: INSTITUTIONAL DEMAND

png(
  "subscription/17_institutional_demand.png",
  width = 1600,
  height = 1000,
  res = 150
)

plot(
  common$log_qib,
  common$day1,
  pch = 19,
  col = adjustcolor("steelblue", 0.5),
  xlab = "Log(1 + QIB Subscription)",
  ylab = "Listing-Day Return (%)",
  main = "Institutional Demand and IPO Listing Gains"
)

abline(
  lm(day1 ~ log_qib, data = common),
  col = "red",
  lwd = 2
)

abline(h = 0, lty = 2)

dev.off()


# 29. GRAPH: SUBSCRIPTION GROUPS

png(
  "subscription/18_subscription_groups.png",
  width = 1600,
  height = 1000,
  res = 150
)

barplot(
  group_summary$median_return,
  names.arg = group_summary$subscription_group,
  col = "darkorange",
  ylab = "Median Listing Return (%)",
  xlab = "Retail Subscription",
  main = "Listing Gains Across Subscription Groups",
  
  ylim = range(
    c(0, group_summary$median_return)
  ) * 1.2
)

abline(h = 0, lty = 2)

dev.off()


# 30. GRAPH: DEMAND CORRELATIONS

png(
  "subscription/19_demand_correlations.png",
  width = 1600,
  height = 1000,
  res = 150
)

barplot(
  cor_tests$correlation,
  
  names.arg = sub(
    "log_", "",
    cor_tests$variable
  ),
  
  col = c(
    "darkorange",
    "steelblue",
    "darkgreen",
    "gray50"
  ),
  
  ylim = c(-1, 1),
  ylab = "Spearman Correlation",
  main = "Investor Demand and Listing Returns"
)

abline(h = 0, lty = 2)

dev.off()


# 31. GRAPH: REGRESSION COEFFICIENTS

effects <- subset(
  regression_results,
  model == "Size_Control" &
    term %in% demand_vars
)

png(
  "subscription/20_demand_coefficients.png",
  width = 1600,
  height = 1000,
  res = 150
)

par(mar = c(5, 10, 4, 2))

positions <- rev(
  seq_len(nrow(effects))
)

plot(
  effects$estimate,
  positions,
  pch = 19,
  col = "steelblue",
  yaxt = "n",
  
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
  
  xlab = "Estimated Coefficient",
  ylab = "",
  main = "Independent Effects of Subscription Demand"
)

axis(
  2,
  at = positions,
  labels = effects$term,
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

abline(v = 0, col = "red", lty = 2)

dev.off()


# 32. GRAPH: QUANTILE EFFECTS

png(
  "subscription/21_quantile_effects.png",
  width = 1600,
  height = 1000,
  res = 150
)

q <- subset(
  quantile_results,
  term %in% demand_vars
)

plot(
  NA,
  xlim = c(0.20, 0.80),
  
  ylim = range(
    c(
      0,
      q$lower_95,
      q$upper_95
    ),
    na.rm = TRUE
  ),
  
  xlab = "Return Quantile",
  ylab = "Estimated Coefficient",
  main = "Subscription Effects Across Return Distribution",
  xaxt = "n"
)

axis(
  1,
  at = c(0.25, 0.50, 0.75),
  labels = c("25th", "50th", "75th")
)

colors <- c(
  "darkorange",
  "steelblue",
  "darkgreen"
)

for (i in seq_along(demand_vars)) {
  
  a <- subset(
    q,
    term == demand_vars[i]
  )
  
  lines(
    a$quantile,
    a$estimate,
    type = "b",
    pch = 19,
    lwd = 2,
    col = colors[i]
  )
  
  arrows(
    a$quantile,
    a$lower_95,
    a$quantile,
    a$upper_95,
    angle = 90,
    code = 3,
    length = 0.04,
    col = colors[i]
  )
}

legend(
  "topleft",
  legend = c("Retail", "QIB", "NII"),
  col = colors,
  lwd = 2,
  pch = 19,
  bty = "n"
)

abline(h = 0, lty = 2)

dev.off()


# 33. GRAPH: AFTERMARKET EFFECTS

png(
  "subscription/22_aftermarket_effects.png",
  width = 1600,
  height = 1000,
  res = 150
)

if (nrow(aftermarket_results) > 0) {
  
  a <- subset(
    aftermarket_results,
    term %in% demand_vars &
      grepl("Day1_Control", model)
  )
  
  values <- sapply(
    horizons,
    function(h) {
      
      b <- subset(
        a,
        model == paste0(h, "_Day1_Control")
      )
      
      b$estimate[
        match(demand_vars, b$term)
      ]
    }
  )
  
  rownames(values) <- c(
    "Retail", "QIB", "NII"
  )
  
  barplot(
    values,
    beside = TRUE,
    col = colors,
    
    names.arg = c(
      "1 Month",
      "3 Months",
      "6 Months",
      "1 Year"
    ),
    
    ylab = "Estimated Demand Coefficient",
    main = "Subscription Demand and Aftermarket Performance",
    legend.text = TRUE,
    
    args.legend = list(
      x = "topright",
      bty = "n"
    )
  )
  
  abline(h = 0, lty = 2)
  
} else {
  
  plot.new()
  
  title("Insufficient aftermarket observations")
}

dev.off()


# 34. GRAPH: ALLOCATION ADJUSTMENT

png(
  "subscription/23_allocation_adjustment.png",
  width = 1600,
  height = 1000,
  res = 150
)

values <- rbind(
  
  Listing = c(
    allocation_summary$mean_listing_return,
    allocation_summary$median_listing_return
  ),
  
  Adjusted = c(
    allocation_summary$mean_adjusted_return,
    allocation_summary$median_adjusted_return
  )
)

barplot(
  values,
  beside = TRUE,
  col = c("darkorange", "steelblue"),
  names.arg = c("Mean", "Median"),
  ylab = "Return (%)",
  main = "Listing Returns Before and After Allocation Adjustment",
  
  ylim = range(
    c(0, values)
  ) * 1.2,
  
  legend.text = c(
    "Conditional Listing Return",
    "Share-Fill Adjusted Proxy"
  ),
  
  args.legend = list(
    x = "topright",
    bty = "n"
  )
)

abline(h = 0, lty = 2)

dev.off()


# 35. SAVE FINAL DATASET

write.csv(
  india,
  "subscription/24_india_subscription_dataset.csv",
  row.names = FALSE
)


# 36. SAVE MODEL OBJECTS

saveRDS(
  list(
    OLS = models,
    Common_Sample = common_models,
    Logistic = logit,
    Quantile = quantile_models,
    Aftermarket = aftermarket_models,
    Robustness = robustness_models
  ),
  "subscription/25_model_objects.rds"
)

capture.output(
  sessionInfo(),
  file = "subscription/26_session_information.txt"
)


# 37. STANDARDIZED EFFECTS

standardized <- common

predictors <- c(
  demand_vars,
  "log_size"
)

for (v in predictors) {
  
  standardized[[v]] <- as.numeric(
    scale(standardized[[v]])
  )
}

standardized_model <- lm(
  day1 ~ log_retail +
    log_qib +
    log_nii +
    log_size +
    year,
  data = standardized
)

standardized_results <- extract_model(
  standardized_model,
  "Standardized_Predictors"
)

write.csv(
  standardized_results,
  "subscription/27_standardized_effects.csv",
  row.names = FALSE
)


# 38. SUBSCRIPTION QUALITY AUDIT

quality_audit <- all_india[, c(
  "symbol",
  "company_name",
  "listing_year",
  "retail",
  "qib",
  "nii",
  "total",
  "final_verified",
  "non_suspect"
)]

write.csv(
  quality_audit,
  "subscription/28_subscription_quality_audit.csv",
  row.names = FALSE
)


# 39. FINAL RESULTS

cat("\n====================================")
cat("\nSTAGE 5 COMPLETED SUCCESSFULLY")
cat("\n====================================")

cat(
  "\nInitial IPOs:",
  nrow(all_india)
)

cat(
  "\nVerified IPOs:",
  nrow(india)
)

cat(
  "\nCore regression sample:",
  nrow(common)
)

cat(
  "\nFundamental sample:",
  nrow(fund)
)

cat(
  "\nValuation sample:",
  nrow(valuation)
)

cat("\n\nSUBSCRIPTION CORRELATIONS:\n")

print(cor_tests)

cat("\n\nMODEL PERFORMANCE:\n")

print(model_fit)

cat("\n\nCOMMON SAMPLE COMPARISON:\n")

print(common_fit)

cat("\n\nSTANDARDIZED EFFECTS:\n")

print(standardized_results)

cat("\n\nALLOCATION ADJUSTMENT:\n")

print(allocation_summary)

cat("\n\nFILES GENERATED:\n")

print(list.files("subscription"))

cat(
  "\nOutput directory:",
  file.path(getwd(), "subscription")
)

cat("\n====================================\n")
