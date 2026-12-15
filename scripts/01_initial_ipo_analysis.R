# Run from the directory containing the two source CSV files.
# Base R only; no packages required.
india <- read.csv('ipos.csv', stringsAsFactors = FALSE)
usa <- read.csv('USA_002_SkyIPO_Operating_2023_2025.csv', stringsAsFactors = FALSE)
india <- subset(india, listing_year %in% 2023:2025)
usa <- subset(usa, substr(ipo_date, 1, 4) %in% 2023:2025 & deal_type == 'ipo')
stopifnot(!anyDuplicated(india$symbol), !anyDuplicated(usa$symbol))
# Returns in percentage points. No imputation or outlier deletion.
secondary <- function(total, initial) {
  ifelse(initial > -100, 100 * ((1 + total/100)/(1 + initial/100) - 1), NA_real_)
}
ind <- data.frame(country='India', symbol=india$symbol, date=india$listing_date,
                  offer_price=india$issue_price, day1=india$listing_day_close_gain_pct,
                  month1=india$ret_1m_vs_listclose_pct)
us <- data.frame(country='USA', symbol=usa$symbol, date=usa$ipo_date,
                 offer_price=usa$offer_price, day1=usa$first_day_return,
                 month1=secondary(usa$return_1m, usa$first_day_return))
combined <- rbind(ind, us)
summary_return <- function(x) {
  x <- x[is.finite(x)]
  c(n=length(x), mean=mean(x), median=median(x), positive_pct=100*mean(x>0))
}
for (d in list(ind, us, subset(us, offer_price >= 5))) {
  print(c(country=d$country[1], candidates=nrow(d)))
  print(rbind(day1=summary_return(d$day1), month1=summary_return(d$month1)))
}
# Audit candidates, not automatic exclusions.
print(subset(us, abs(day1)>100 | is.na(day1)))
print(table(india$securityType, useNA='ifany'))
write.csv(combined, 'IPO_preliminary_comparison.csv', row.names=FALSE)
