
# ============================================================
# THE ECONOMICS OF IPO ACCESS
# India vs United States (2023-2025)
# Author: Neel Nanavati
# Stage 4: Econometric Modeling
# ============================================================


# 1. WORKING DIRECTORY

setwd("/Users/neelnanavati/Downloads/IPO Research ")

dir.create("econometrics", showWarnings = FALSE)

set.seed(123)


# 2. REQUIRED PACKAGES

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


# 3. IMPORT MASTER DATASET

ipo <- read.csv(
  "validation/10_IPO_master_flagged.csv",
  stringsAsFactors = FALSE
)

ipo$india <- as.integer(ipo$country == "India")

ipo$year <- factor(
  ipo$year,
  levels = c(2023, 2024, 2025)
)

ipo$positive <- ifelse(
  is.finite(ipo$day1),
  as.integer(ipo$day1 > 0),
  NA
)

ipo$country <- factor(
  ipo$country,
  levels = c("USA", "India")
)

ipo$date <- as.Date(ipo$date)

ipo <- subset(
  ipo,
  is.finite(day1) &
    !is.na(year) &
    !is.na(india)
)

# Alternative sample restriction

filtered <- subset(
  ipo,
  country == "India" |
    (country == "USA" & offer_price >= 5)
)

samples <- list(
  Full = ipo,
  USA5 = filtered
)

cat("\n--- REGRESSION SAMPLE ---\n")

print(table(ipo$country, ipo$year))

cat("\nFiltered sample:\n")

print(table(filtered$country, filtered$year))


# 4. ROBUST REGRESSION OUTPUT FUNCTION

robust_table <- function(model, model_name,
                         sample_name) {
  
  result <- coeftest(
    model,
    vcov. = vcovHC(model, type = "HC3")
  )
  
  critical <- if (inherits(model, "glm")) {
    qnorm(0.975)
  } else {
    qt(0.975, df.residual(model))
  }
  
  data.frame(
    model = model_name,
    sample = sample_name,
    term = rownames(result),
    estimate = result[, 1],
    robust_se = result[, 2],
    statistic = result[, 3],
    p_value = result[, 4],
    lower_95 = result[, 1] -
      critical * result[, 2],
    upper_95 = result[, 1] +
      critical * result[, 2],
    observations = nobs(model),
    row.names = NULL
  )
}


# 5. MODELS 1-3: COUNTRY AND YEAR EFFECTS

ols_results <- data.frame()

model_fit <- data.frame()

ols_models <- list()

for (s in names(samples)) {
  
  d <- samples[[s]]
  
  models <- list(
    
    M1 = lm(
      day1 ~ india,
      data = d
    ),
    
    M2 = lm(
      day1 ~ india + year,
      data = d
    ),
    
    M3 = lm(
      day1 ~ india * year,
      data = d
    )
  )
  
  ols_models[[s]] <- models
  
  for (m in names(models)) {
    
    fit <- models[[m]]
    
    ols_results <- rbind(
      ols_results,
      robust_table(fit, m, s)
    )
    
    model_fit <- rbind(
      model_fit,
      data.frame(
        sample = s,
        model = m,
        observations = nobs(fit),
        r_squared = summary(fit)$r.squared,
        adjusted_r_squared =
          summary(fit)$adj.r.squared
      )
    )
  }
}

cat("\n--- OLS REGRESSION RESULTS ---\n")

print(ols_results)

write.csv(
  ols_results,
  "econometrics/01_OLS_results.csv",
  row.names = FALSE
)

write.csv(
  model_fit,
  "econometrics/02_model_fit.csv",
  row.names = FALSE
)


# 6. ESTIMATE COUNTRY ADVANTAGE BY YEAR

# Linear combinations of interaction coefficients.

year_effects <- data.frame()

for (s in names(ols_models)) {
  
  fit <- ols_models[[s]]$M3
  
  b <- coef(fit)
  
  V <- vcovHC(fit, type = "HC3")
  
  for (yr in c("2023", "2024", "2025")) {
    
    L <- setNames(
      rep(0, length(b)),
      names(b)
    )
    
    L["india"] <- 1
    
    if (yr != "2023") {
      
      interaction <- paste0("india:year", yr)
      
      L[interaction] <- 1
    }
    
    estimate <- sum(L * b)
    
    se <- sqrt(
      as.numeric(t(L) %*% V %*% L)
    )
    
    critical <- qt(
      0.975, df.residual(fit)
    )
    
    p <- 2 * pt(
      -abs(estimate / se),
      df.residual(fit)
    )
    
    year_effects <- rbind(
      year_effects,
      data.frame(
        sample = s,
        year = yr,
        india_advantage = estimate,
        robust_se = se,
        lower_95 = estimate - critical * se,
        upper_95 = estimate + critical * se,
        p_value = p
      )
    )
  }
}

cat("\n--- COUNTRY ADVANTAGE BY YEAR ---\n")

print(year_effects)

write.csv(
  year_effects,
  "econometrics/03_country_year_effects.csv",
  row.names = FALSE
)


# 7. MODEL 4: LOGISTIC REGRESSION

# Dependent variable:
# 1 = positive listing return
# 0 = zero or negative listing return

logit_results <- data.frame()

probability_results <- data.frame()

logit_models <- list()

for (s in names(samples)) {
  
  d <- samples[[s]]
  
  fit <- glm(
    positive ~ india + year,
    family = binomial(link = "logit"),
    data = d
  )
  
  logit_models[[s]] <- fit
  
  result <- robust_table(
    fit, "M4_Logit", s
  )
  
  result$odds_ratio <- exp(result$estimate)
  
  result$odds_lower <- exp(result$lower_95)
  
  result$odds_upper <- exp(result$upper_95)
  
  logit_results <- rbind(
    logit_results,
    result
  )
  
  for (yr in levels(d$year)) {
    
    newdata <- data.frame(
      india = c(0, 1),
      year = factor(
        rep(yr, 2),
        levels = levels(d$year)
      )
    )
    
    predictions <- predict(
      fit,
      newdata = newdata,
      type = "response"
    )
    
    probability_results <- rbind(
      probability_results,
      data.frame(
        sample = s,
        year = yr,
        USA_probability = predictions[1],
        India_probability = predictions[2],
        probability_gap_pp =
          100 * (predictions[2] - predictions[1])
      )
    )
  }
}

cat("\n--- LOGISTIC REGRESSION ---\n")

print(logit_results)

print(probability_results)

write.csv(
  logit_results,
  "econometrics/04_logistic_regression.csv",
  row.names = FALSE
)

write.csv(
  probability_results,
  "econometrics/05_predicted_probabilities.csv",
  row.names = FALSE
)


# 8. MODEL 5: QUANTILE REGRESSION

# Estimate effects at different points
# in the IPO return distribution.

quantile_results <- data.frame()

for (s in names(samples)) {
  
  d <- samples[[s]]
  
  for (tau in c(0.25, 0.50, 0.75)) {
    
    fit <- rq(
      day1 ~ india + year,
      tau = tau,
      data = d
    )
    
    result <- summary(
      fit,
      se = "boot",
      R = 2000
    )$coefficients
    
    quantile_results <- rbind(
      quantile_results,
      data.frame(
        sample = s,
        quantile = tau,
        term = rownames(result),
        estimate = result[, 1],
        bootstrap_se = result[, 2],
        statistic = result[, 3],
        p_value = result[, 4],
        lower_95 =
          result[, 1] - 1.96 * result[, 2],
        upper_95 =
          result[, 1] + 1.96 * result[, 2],
        observations = nrow(d),
        row.names = NULL
      )
    )
  }
}

cat("\n--- QUANTILE REGRESSION ---\n")

print(quantile_results)

write.csv(
  quantile_results,
  "econometrics/06_quantile_regression.csv",
  row.names = FALSE
)


# 9. MODEL 6: AFTERMARKET REGRESSIONS

# Does first-day performance predict
# subsequent aftermarket returns?

# US return definitions remain provisional.

horizons <- c(
  "month1", "month3", "month6", "year1"
)

aftermarket_results <- data.frame()

for (s in names(samples)) {
  
  d <- samples[[s]]
  
  for (h in horizons) {
    
    valid <- subset(
      d,
      is.finite(d[[h]])
    )
    
    formula <- as.formula(
      paste(h, "~ day1 * india + year")
    )
    
    fit <- lm(
      formula,
      data = valid
    )
    
    result <- robust_table(
      fit,
      paste0("M6_", h),
      s
    )
    
    result$horizon <- h
    
    aftermarket_results <- rbind(
      aftermarket_results,
      result
    )
  }
}

aftermarket_results$adjusted_p <- ave(
  aftermarket_results$p_value,
  aftermarket_results$term,
  FUN = function(x) {
    p.adjust(x, method = "holm")
  }
)

cat("\n--- AFTERMARKET REGRESSIONS ---\n")

print(aftermarket_results)

write.csv(
  aftermarket_results,
  "econometrics/07_aftermarket_regressions.csv",
  row.names = FALSE
)


# 10. COUNTRY-SPECIFIC AFTERMARKET EFFECTS

# The day1 coefficient represents the US slope.
# The Indian slope equals day1 + day1:india.

slope_results <- data.frame()

for (s in names(samples)) {
  
  d <- samples[[s]]
  
  for (h in horizons) {
    
    fit <- lm(
      as.formula(
        paste(h, "~ day1 * india + year")
      ),
      data = subset(d, is.finite(d[[h]]))
    )
    
    b <- coef(fit)
    
    V <- vcovHC(fit, type = "HC3")
    
    for (ct in c("USA", "India")) {
      
      L <- setNames(
        rep(0, length(b)),
        names(b)
      )
      
      L["day1"] <- 1
      
      if (ct == "India") {
        L["day1:india"] <- 1
      }
      
      estimate <- sum(L * b)
      
      se <- sqrt(
        as.numeric(t(L) %*% V %*% L)
      )
      
      critical <- qt(
        0.975, df.residual(fit)
      )
      
      slope_results <- rbind(
        slope_results,
        data.frame(
          sample = s,
          country = ct,
          horizon = h,
          slope = estimate,
          robust_se = se,
          lower_95 = estimate - critical * se,
          upper_95 = estimate + critical * se,
          p_value = 2 * pt(
            -abs(estimate / se),
            df.residual(fit)
          )
        )
      )
    }
  }
}

slope_results$adjusted_p <- p.adjust(
  slope_results$p_value,
  method = "holm"
)

write.csv(
  slope_results,
  "econometrics/08_country_aftermarket_slopes.csv",
  row.names = FALSE
)


# 11. MODEL 7: SENSITIVITY ANALYSIS

winsorize <- function(x) {
  
  limits <- quantile(
    x,
    probs = c(0.01, 0.99),
    na.rm = TRUE
  )
  
  pmax(
    limits[1],
    pmin(x, limits[2])
  )
}

sensitivity_results <- data.frame()

for (s in names(samples)) {
  
  d <- samples[[s]]
  
  d$winsorized_day1 <- ave(
    d$day1,
    d$country,
    FUN = winsorize
  )
  
  models <- list(
    
    Original = lm(
      day1 ~ india + year,
      data = d
    ),
    
    Winsorized = lm(
      winsorized_day1 ~ india + year,
      data = d
    ),
    
    Excluding_extremes = lm(
      day1 ~ india + year,
      data = subset(d, abs(day1) <= 100)
    )
  )
  
  for (m in names(models)) {
    
    result <- robust_table(
      models[[m]], m, s
    )
    
    sensitivity_results <- rbind(
      sensitivity_results,
      subset(result, term == "india")
    )
  }
}

cat("\n--- SENSITIVITY REGRESSIONS ---\n")

print(sensitivity_results)

write.csv(
  sensitivity_results,
  "econometrics/09_sensitivity_regressions.csv",
  row.names = FALSE
)


# 12. HETEROSKEDASTICITY DIAGNOSTICS

diagnostics <- data.frame()

for (s in names(ols_models)) {
  
  fit <- ols_models[[s]]$M2
  
  bp <- bptest(fit)
  
  diagnostics <- rbind(
    diagnostics,
    data.frame(
      sample = s,
      test = "Breusch-Pagan",
      statistic = unname(bp$statistic),
      p_value = bp$p.value
    )
  )
}

cat("\n--- MODEL DIAGNOSTICS ---\n")

print(diagnostics)

write.csv(
  diagnostics,
  "econometrics/10_model_diagnostics.csv",
  row.names = FALSE
)


# 13. GRAPH: COUNTRY EFFECT BY YEAR

png(
  "econometrics/11_country_year_effects.png",
  width = 1600,
  height = 1000,
  res = 150
)

full <- subset(
  year_effects,
  sample == "Full"
)

restricted <- subset(
  year_effects,
  sample == "USA5"
)

plot(
  as.numeric(full$year) - 0.05,
  full$india_advantage,
  type = "b",
  pch = 19,
  col = "steelblue",
  lwd = 2,
  xaxt = "n",
  xlim = c(2022.8, 2025.2),
  ylim = range(c(
    0,
    year_effects$lower_95,
    year_effects$upper_95
  )),
  xlab = "Year",
  ylab = "India Minus USA (Percentage Points)",
  main = "Estimated Country Advantage by Year"
)

axis(1, at = 2023:2025)

arrows(
  as.numeric(full$year) - 0.05,
  full$lower_95,
  as.numeric(full$year) - 0.05,
  full$upper_95,
  angle = 90,
  code = 3,
  length = 0.05,
  col = "steelblue"
)

lines(
  as.numeric(restricted$year) + 0.05,
  restricted$india_advantage,
  type = "b",
  pch = 19,
  col = "darkorange",
  lwd = 2
)

arrows(
  as.numeric(restricted$year) + 0.05,
  restricted$lower_95,
  as.numeric(restricted$year) + 0.05,
  restricted$upper_95,
  angle = 90,
  code = 3,
  length = 0.05,
  col = "darkorange"
)

abline(h = 0, lty = 2)

legend(
  "topright",
  legend = c("Full sample", "US $5 minimum"),
  col = c("steelblue", "darkorange"),
  lwd = 2,
  pch = 19,
  bty = "n"
)

dev.off()


# 14. GRAPH: QUANTILE REGRESSION

q <- subset(
  quantile_results,
  term == "india"
)

png(
  "econometrics/12_quantile_effects.png",
  width = 1600,
  height = 1000,
  res = 150
)

plot(
  NA,
  xlim = c(0.15, 0.85),
  ylim = range(c(0, q$lower_95, q$upper_95)),
  xaxt = "n",
  xlab = "Return Quantile",
  ylab = "India Coefficient (Percentage Points)",
  main = "Country Effects Across Return Distribution"
)

axis(
  1,
  at = c(0.25, 0.50, 0.75),
  labels = c("25th", "50th", "75th")
)

colors <- c(
  Full = "steelblue",
  USA5 = "darkorange"
)

for (s in names(samples)) {
  
  d <- subset(q, sample == s)
  
  offset <- ifelse(s == "Full", -0.015, 0.015)
  
  x <- d$quantile + offset
  
  lines(
    x,
    d$estimate,
    type = "b",
    pch = 19,
    lwd = 2,
    col = colors[s]
  )
  
  arrows(
    x, d$lower_95,
    x, d$upper_95,
    angle = 90,
    code = 3,
    length = 0.05,
    col = colors[s]
  )
}

abline(h = 0, lty = 2)

legend(
  "topright",
  legend = c("Full sample", "US $5 minimum"),
  col = colors,
  lwd = 2,
  pch = 19,
  bty = "n"
)

dev.off()


# 15. GRAPH: PREDICTED PROBABILITIES

png(
  "econometrics/13_predicted_probabilities.png",
  width = 1600,
  height = 1000,
  res = 150
)

p <- subset(
  probability_results,
  sample == "Full"
)

prob_matrix <- rbind(
  India = 100 * p$India_probability,
  USA = 100 * p$USA_probability
)

barplot(
  prob_matrix,
  beside = TRUE,
  col = c("darkorange", "steelblue"),
  names.arg = p$year,
  ylim = c(0, 100),
  ylab = "Predicted Probability (%)",
  main = "Model-Based Probability of Listing Gains",
  legend.text = TRUE
)

dev.off()


# 16. GRAPH: REGRESSION SENSITIVITY

png(
  "econometrics/14_regression_sensitivity.png",
  width = 1800,
  height = 1200,
  res = 150
)

par(mar = c(5, 14, 4, 2))

d <- sensitivity_results

positions <- rev(seq_len(nrow(d)))

plot(
  d$estimate,
  positions,
  xlim = range(c(0, d$lower_95, d$upper_95)),
  ylim = c(0.5, nrow(d) + 0.5),
  yaxt = "n",
  pch = 19,
  col = "steelblue",
  xlab = "India Coefficient (Percentage Points)",
  ylab = "",
  main = "Robustness of Estimated Country Effect"
)

axis(
  2,
  at = positions,
  labels = paste(d$sample, d$model, sep = ": "),
  las = 1,
  cex.axis = 0.75
)

arrows(
  d$lower_95,
  positions,
  d$upper_95,
  positions,
  angle = 90,
  code = 3,
  length = 0.05
)

abline(v = 0, lty = 2, col = "red")

dev.off()


# 17. SAVE MODEL OBJECTS

saveRDS(
  list(
    ols = ols_models,
    logistic = logit_models
  ),
  "econometrics/15_model_objects.rds"
)


# 18. SAVE SESSION INFORMATION

capture.output(
  sessionInfo(),
  file = "econometrics/16_session_information.txt"
)


# 19. FINAL CONFIRMATION

cat("\n========================================")
cat("\nSTAGE 4 COMPLETED SUCCESSFULLY")
cat("\n========================================")

cat("\nFull regression sample:", nrow(ipo))
cat("\nFiltered sample:", nrow(filtered))
cat("\nStandard errors: HC3 robust")
cat("\nQuantile bootstrap repetitions: 2000")
cat("\nResults folder:", file.path(getwd(), "econometrics"))
cat("\nAll findings remain exploratory.")
cat("\n========================================\n")
