
# ============================================================
# THE ECONOMICS OF IPO ACCESS
# India vs United States (2023-2025)
# Author: Neel Nanavati
# Stage 3: Statistical Hypothesis Testing
# ============================================================


# 1. WORKING DIRECTORY

setwd("/Users/neelnanavati/Downloads/IPO Research ")

dir.create("hypothesis", showWarnings = FALSE)

set.seed(123)

alpha <- 0.05


# 2. IMPORT MASTER DATASET

ipo <- read.csv(
  "validation/10_IPO_master_flagged.csv",
  stringsAsFactors = FALSE
)

india <- subset(ipo, country == "India")
usa <- subset(ipo, country == "USA")

usa5 <- subset(usa, offer_price >= 5)

cat("\n--- SAMPLE SIZE ---\n")
cat("India:", nrow(india), "\n")
cat("USA:", nrow(usa), "\n")
cat("USA $5 filter:", nrow(usa5), "\n")


# 3. PREPARE VALID FIRST-DAY RETURNS

clean <- function(x) {
  x[is.finite(x)]
}

i <- clean(india$day1)
u <- clean(usa$day1)
u5 <- clean(usa5$day1)


# 4. H1: ARE AVERAGE LISTING GAINS POSITIVE?

cat("\n--- H1: POSITIVE AVERAGE LISTING GAINS ---\n")

h1_india <- t.test(
  i, mu = 0, alternative = "greater"
)

h1_usa <- t.test(
  u, mu = 0, alternative = "greater"
)

h1_usa5 <- t.test(
  u5, mu = 0, alternative = "greater"
)

print(h1_india)
print(h1_usa)
print(h1_usa5)


# 5. H2: DIFFERENCE IN AVERAGE RETURNS

# Welch's t-test allows unequal variances.

cat("\n--- H2: DIFFERENCE IN MEAN RETURNS ---\n")

h2_raw <- t.test(
  i, u,
  alternative = "two.sided",
  var.equal = FALSE
)

h2_filtered <- t.test(
  i, u5,
  alternative = "two.sided",
  var.equal = FALSE
)

print(h2_raw)
print(h2_filtered)


# 6. H3: BOOTSTRAP MEDIAN DIFFERENCE

# Resample each country independently.
# Estimate the India minus USA median difference.

bootstrap_median <- function(x, y, B = 10000) {
  
  differences <- replicate(
    B,
    median(sample(x, length(x), replace = TRUE)) -
      median(sample(y, length(y), replace = TRUE))
  )
  
  c(
    difference = median(x) - median(y),
    lower_95 = unname(quantile(differences, 0.025)),
    upper_95 = unname(quantile(differences, 0.975))
  )
}

median_results <- rbind(
  India_vs_USA = bootstrap_median(i, u),
  India_vs_USA5 = bootstrap_median(i, u5)
)

cat("\n--- H3: MEDIAN DIFFERENCE ---\n")

print(round(median_results, 4))

write.csv(
  median_results,
  "hypothesis/01_median_confidence_intervals.csv"
)


# 7. H4: PROBABILITY OF POSITIVE LISTING GAINS

cat("\n--- H4: POSITIVE RETURN PROPORTIONS ---\n")

h4_raw <- prop.test(
  x = c(sum(i > 0), sum(u > 0)),
  n = c(length(i), length(u)),
  alternative = "greater",
  correct = FALSE
)

h4_filtered <- prop.test(
  x = c(sum(i > 0), sum(u5 > 0)),
  n = c(length(i), length(u5)),
  alternative = "greater",
  correct = FALSE
)

print(h4_raw)
print(h4_filtered)


# 8. H5: DIFFERENCE IN RETURN DISTRIBUTIONS

# Wilcoxon rank-sum test.
# This tests relative ranks, not strictly medians.

cat("\n--- H5: RETURN DISTRIBUTIONS ---\n")

h5_raw <- wilcox.test(
  i, u,
  alternative = "two.sided",
  exact = FALSE
)

h5_filtered <- wilcox.test(
  i, u5,
  alternative = "two.sided",
  exact = FALSE
)

print(h5_raw)
print(h5_filtered)


# 9. EFFECT SIZES

# Quantify the magnitude of differences,
# not just statistical significance.

cliff_delta <- function(x, y) {
  mean(sign(outer(x, y, "-")))
}

effect_sizes <- data.frame(
  comparison = c("India vs USA", "India vs USA5"),
  
  mean_difference = c(
    mean(i) - mean(u),
    mean(i) - mean(u5)
  ),
  
  median_difference = c(
    median(i) - median(u),
    median(i) - median(u5)
  ),
  
  positive_gap_pp = 100 * c(
    mean(i > 0) - mean(u > 0),
    mean(i > 0) - mean(u5 > 0)
  ),
  
  cliffs_delta = c(
    cliff_delta(i, u),
    cliff_delta(i, u5)
  )
)

cat("\n--- EFFECT SIZES ---\n")

print(effect_sizes)

write.csv(
  effect_sizes,
  "hypothesis/02_effect_sizes.csv",
  row.names = FALSE
)


# 10. H6: LISTING GAINS AND AFTERMARKET RETURNS

# Spearman correlation is less sensitive to
# extreme observations than Pearson correlation.

horizons <- c("month1", "month3", "month6", "year1")

samples <- list(
  India = india,
  USA = usa,
  USA5 = usa5
)

correlation_results <- data.frame()

for (sample_name in names(samples)) {
  
  d <- samples[[sample_name]]
  
  for (h in horizons) {
    
    valid <- is.finite(d$day1) &
      is.finite(d[[h]])
    
    x <- d$day1[valid]
    y <- d[[h]][valid]
    
    if (length(x) < 3 ||
        length(unique(x)) < 2 ||
        length(unique(y)) < 2) next
    
    test <- cor.test(
      x, y,
      method = "spearman",
      exact = FALSE
    )
    
    correlation_results <- rbind(
      correlation_results,
      data.frame(
        sample = sample_name,
        horizon = h,
        observations = length(x),
        correlation = unname(test$estimate),
        p_value = test$p.value
      )
    )
  }
}

correlation_results$adjusted_p <- p.adjust(
  correlation_results$p_value,
  method = "holm"
)

correlation_results$significant <-
  correlation_results$adjusted_p < alpha

cat("\n--- H6: LISTING GAINS AND REVERSALS ---\n")

print(correlation_results)

write.csv(
  correlation_results,
  "hypothesis/03_aftermarket_correlations.csv",
  row.names = FALSE
)


# 11. H7: AFTERMARKET MEDIAN RETURNS

# Exact sign test.
# Tests positive versus negative returns.
# Zero returns are excluded from the sign test.

aftermarket_results <- data.frame()

for (sample_name in names(samples)) {
  
  d <- samples[[sample_name]]
  
  for (h in horizons) {
    
    x <- clean(d[[h]])
    
    nonzero <- x[x != 0]
    
    if (length(nonzero) == 0) next
    
    test <- binom.test(
      sum(nonzero > 0),
      length(nonzero),
      p = 0.5,
      alternative = "two.sided"
    )
    
    aftermarket_results <- rbind(
      aftermarket_results,
      data.frame(
        sample = sample_name,
        horizon = h,
        observations = length(x),
        zero_returns = sum(x == 0),
        mean_return = mean(x),
        median_return = median(x),
        positive_pct = 100 * mean(x > 0),
        p_value = test$p.value
      )
    )
  }
}

aftermarket_results$adjusted_p <- p.adjust(
  aftermarket_results$p_value,
  method = "holm"
)

aftermarket_results$significant <-
  aftermarket_results$adjusted_p < alpha

cat("\n--- H7: AFTERMARKET PERFORMANCE ---\n")

print(aftermarket_results)

write.csv(
  aftermarket_results,
  "hypothesis/04_aftermarket_tests.csv",
  row.names = FALSE
)


# 12. YEAR-BY-YEAR HYPOTHESIS TESTS

yearly_tests <- data.frame()

for (yr in 2023:2025) {
  
  for (sample_name in c("USA", "USA5")) {
    
    comparison <- samples[[sample_name]]
    
    x <- clean(india$day1[india$year == yr])
    
    y <- clean(
      comparison$day1[comparison$year == yr]
    )
    
    if (length(x) < 2 || length(y) < 2) next
    
    mean_test <- t.test(x, y)
    
    rank_test <- wilcox.test(
      x, y,
      exact = FALSE
    )
    
    yearly_tests <- rbind(
      yearly_tests,
      data.frame(
        year = yr,
        comparison = paste("India vs", sample_name),
        india_n = length(x),
        usa_n = length(y),
        india_mean = mean(x),
        usa_mean = mean(y),
        india_median = median(x),
        usa_median = median(y),
        mean_p_value = mean_test$p.value,
        rank_p_value = rank_test$p.value
      )
    )
  }
}

yearly_tests$mean_adjusted_p <- p.adjust(
  yearly_tests$mean_p_value,
  method = "holm"
)

yearly_tests$rank_adjusted_p <- p.adjust(
  yearly_tests$rank_p_value,
  method = "holm"
)

cat("\n--- YEARLY HYPOTHESIS TESTS ---\n")

print(yearly_tests)

write.csv(
  yearly_tests,
  "hypothesis/05_yearly_tests.csv",
  row.names = FALSE
)


# 13. CONSOLIDATED HYPOTHESIS TABLE

hypothesis_results <- data.frame(
  
  hypothesis = c(
    "H1", "H1", "H1",
    "H2", "H2",
    "H4", "H4",
    "H5", "H5"
  ),
  
  test = c(
    rep("One-sample t-test", 3),
    rep("Welch t-test", 2),
    rep("Proportion test", 2),
    rep("Wilcoxon test", 2)
  ),
  
  comparison = c(
    "India vs zero",
    "USA vs zero",
    "USA5 vs zero",
    "India vs USA",
    "India vs USA5",
    "India vs USA",
    "India vs USA5",
    "India vs USA",
    "India vs USA5"
  ),
  
  p_value = c(
    h1_india$p.value,
    h1_usa$p.value,
    h1_usa5$p.value,
    h2_raw$p.value,
    h2_filtered$p.value,
    h4_raw$p.value,
    h4_filtered$p.value,
    h5_raw$p.value,
    h5_filtered$p.value
  )
)

hypothesis_results$adjusted_p <- ave(
  hypothesis_results$p_value,
  hypothesis_results$hypothesis,
  FUN = function(x) p.adjust(x, method = "holm")
)

hypothesis_results$conclusion <- ifelse(
  hypothesis_results$adjusted_p < alpha,
  "Reject null hypothesis",
  "Fail to reject null hypothesis"
)

cat("\n--- CONSOLIDATED HYPOTHESIS RESULTS ---\n")

print(hypothesis_results)

write.csv(
  hypothesis_results,
  "hypothesis/06_hypothesis_results.csv",
  row.names = FALSE
)


# 14. CONFIDENCE INTERVALS FOR MEAN DIFFERENCES

mean_intervals <- data.frame(
  comparison = c("India vs USA", "India vs USA5"),
  difference = c(
    mean(i) - mean(u),
    mean(i) - mean(u5)
  ),
  lower_95 = c(
    h2_raw$conf.int[1],
    h2_filtered$conf.int[1]
  ),
  upper_95 = c(
    h2_raw$conf.int[2],
    h2_filtered$conf.int[2]
  )
)

write.csv(
  mean_intervals,
  "hypothesis/07_mean_confidence_intervals.csv",
  row.names = FALSE
)


# 15. GRAPH: MEDIAN DIFFERENCE CONFIDENCE INTERVALS

png(
  "hypothesis/08_median_confidence_intervals.png",
  width = 1600,
  height = 1000,
  res = 150
)

par(mar = c(5, 10, 4, 2))

plot(
  median_results[, "difference"],
  c(2, 1),
  xlim = range(c(
    0,
    median_results[, "lower_95"],
    median_results[, "upper_95"]
  )),
  ylim = c(0.5, 2.5),
  yaxt = "n",
  pch = 19,
  cex = 1.8,
  col = "steelblue",
  xlab = "Median Difference (Percentage Points)",
  ylab = "",
  main = "India Minus US Median Listing Returns"
)

axis(
  2,
  at = c(2, 1),
  labels = c("Full US sample", "US $5 minimum"),
  las = 1
)

arrows(
  median_results[, "lower_95"],
  c(2, 1),
  median_results[, "upper_95"],
  c(2, 1),
  angle = 90,
  code = 3,
  length = 0.08,
  lwd = 2
)

abline(v = 0, lty = 2, col = "red")

dev.off()


# 16. GRAPH: AFTERMARKET CORRELATIONS

cor_matrix <- sapply(
  names(samples),
  function(s) {
    
    d <- subset(
      correlation_results,
      sample == s
    )
    
    d$correlation[match(horizons, d$horizon)]
  }
)

png(
  "hypothesis/09_aftermarket_correlations.png",
  width = 1600,
  height = 1000,
  res = 150
)

barplot(
  t(cor_matrix),
  beside = TRUE,
  col = c("darkorange", "steelblue", "darkgreen"),
  names.arg = c("1 Month", "3 Months",
                "6 Months", "1 Year"),
  ylim = c(-1, 1),
  main = "Listing Gains and Aftermarket Performance",
  ylab = "Spearman Correlation",
  legend.text = names(samples)
)

abline(h = 0, lty = 2)

dev.off()


# 17. GRAPH: EMPIRICAL RETURN DISTRIBUTIONS

png(
  "hypothesis/10_return_distributions.png",
  width = 1600,
  height = 1000,
  res = 150
)

plot(
  ecdf(i),
  col = "darkorange",
  lwd = 2,
  xlim = c(-100, 200),
  main = "Cumulative Distribution of Listing Returns",
  xlab = "First-Day Return (%)",
  ylab = "Cumulative Proportion",
  verticals = TRUE,
  do.points = FALSE
)

lines(
  ecdf(u),
  col = "steelblue",
  lwd = 2,
  verticals = TRUE,
  do.points = FALSE
)

lines(
  ecdf(u5),
  col = "darkgreen",
  lwd = 2,
  verticals = TRUE,
  do.points = FALSE
)

legend(
  "bottomright",
  legend = c("India", "USA", "USA $5 minimum"),
  col = c("darkorange", "steelblue", "darkgreen"),
  lwd = 2,
  bty = "n"
)

abline(v = 0, lty = 2)

dev.off()


# 18. SAVE SESSION INFORMATION

capture.output(
  sessionInfo(),
  file = "hypothesis/11_session_information.txt"
)


# 19. FINAL CONFIRMATION

cat("\n========================================")
cat("\nSTAGE 3 COMPLETED SUCCESSFULLY")
cat("\n========================================")

cat("\nSignificance level:", alpha)
cat("\nBootstrap repetitions: 10000")
cat("\nMultiple testing adjustment: Holm")
cat("\nResults folder:", file.path(getwd(), "hypothesis"))
cat("\nAll findings remain exploratory.")
cat("\n========================================\n")
