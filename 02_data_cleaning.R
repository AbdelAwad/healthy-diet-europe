# Data completeness and missingness ----

source("01_data_import.R")

sum(is.na(fao))
colSums(is.na(fao))
mean(is.na(fao$Value)) * 100

table(fao$Flag.Description[is.na(fao$Value)])
table(fao$Item[is.na(fao$Value)])
table(fao$Year[is.na(fao$Value)])

table(fao$Item[is.na(fao$Value)],
      fao$Year[is.na(fao$Value)])

sort(table(fao$Area[is.na(fao$Value)]), decreasing = TRUE)

# Duplicate assessment ----

sum(duplicated(fao))

sum(duplicated(fao[, c("Area", "Year", "Item", "Unit")]))

# EU-27 study sample ----

eu_countries <- c(
  "Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus",
  "Czechia", "Denmark", "Estonia", "Finland", "France",
  "Germany", "Greece", "Hungary", "Ireland", "Italy",
  "Latvia", "Lithuania", "Luxembourg", "Malta",
  "Netherlands (Kingdom of the)", "Poland", "Portugal",
  "Romania", "Slovakia", "Slovenia", "Spain", "Sweden"
)

setdiff(eu_countries, unique(fao$Area))

indicators <- c(
  "Cost of a healthy diet (CoHD)",
  "Prevalence of unaffordability (PUA)"
)

eu_data <- fao[
  fao$Area %in% eu_countries &
    fao$Item %in% indicators,
  c("Area", "Year", "Item", "Unit", "Value", "Flag")
]

dim(eu_data)
table(eu_data$Item)
table(eu_data$Year)
table(eu_data$Item, eu_data$Unit)
table(eu_data$Item, is.na(eu_data$Value))

# Retain PPP-adjusted costs for cross-country comparisons ----

eu_data <- eu_data[
  eu_data$Unit %in% c("Int$ (PPP) per person per day", "%"),
]

# Construct country-year panel ----

cost <- eu_data[
  eu_data$Item == "Cost of a healthy diet (CoHD)",
  c("Area", "Year", "Value")
]

affordability <- eu_data[
  eu_data$Item == "Prevalence of unaffordability (PUA)",
  c("Area", "Year", "Value")
]

names(cost)[3] <- "cost_ppp"
names(affordability)[3] <- "unaffordability_pct"

stopifnot(!anyDuplicated(cost[c("Area", "Year")]))
stopifnot(!anyDuplicated(affordability[c("Area", "Year")]))

eu_final <- merge(
  cost,
  affordability,
  by = c("Area", "Year"),
  all = TRUE
)

# Panel validation ----

dim(eu_final)
head(eu_final)
colSums(is.na(eu_final))

stopifnot(
  nrow(eu_final) == 243,
  length(unique(eu_final$Area)) == 27,
  setequal(eu_final$Year, 2017:2025),
  !anyNA(eu_final),
  !anyDuplicated(eu_final[c("Area", "Year")]),
  all(eu_final$cost_ppp > 0),
  all(eu_final$unaffordability_pct >= 0 &
        eu_final$unaffordability_pct <= 100)
)