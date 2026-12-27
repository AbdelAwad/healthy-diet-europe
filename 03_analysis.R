# Descriptive statistics ----

source("02_data_cleaning.R")

summary(eu_final[, c("cost_ppp", "unaffordability_pct")])

# Annual unweighted means across EU-27 countries

annual_trends <- aggregate(
  cbind(cost_ppp, unaffordability_pct) ~ Year,
  data = eu_final,
  FUN = mean
)

annual_trends$cost_ppp <- round(annual_trends$cost_ppp, 2)

annual_trends$unaffordability_pct <- round(
  annual_trends$unaffordability_pct, 2
)

print(annual_trends)

# Country-level changes (2017–2025) ----

baseline <- subset(eu_final, Year == 2017)
latest <- subset(eu_final, Year == 2025)

country_changes <- merge(
  baseline,
  latest,
  by = "Area",
  suffixes = c("_2017", "_2025")
)

country_changes$cost_change_pct <- with(
  country_changes,
  (cost_ppp_2025 / cost_ppp_2017 - 1) * 100
)

# Absolute change in percentage points
country_changes$unaffordability_change_pp <- with(
  country_changes,
  unaffordability_pct_2025 - unaffordability_pct_2017
)

country_changes <- subset(
  country_changes,
  select = -c(Year_2017, Year_2025)
)

country_changes <- country_changes[
  order(-country_changes$cost_change_pct),
]

print(country_changes)

# Correlation and linear regression ----

cor_test <- with(
  country_changes,
  cor.test(cost_change_pct, unaffordability_change_pp)
)

model <- lm(
  unaffordability_change_pp ~ cost_change_pct,
  data = country_changes
)

print(cor_test)
print(summary(model))
print(confint(model))

# Export results ----

dir.create("results", showWarnings = FALSE)

write.csv(
  annual_trends,
  "results/annual_trends.csv",
  row.names = FALSE
)

write.csv(
  country_changes,
  "results/country_changes.csv",
  row.names = FALSE
)