# Assess data completeness and identify duplicate observations

source("01_data_import.R")

sum(is.na(fao))

colSums(is.na(fao))

# Calculate the percentage of missing values
mean(is.na(fao$Value)) * 100

# Examine the reasons for missing values
table(fao$Flag.Description[is.na(fao$Value)])

# Examine missing values by dietary indicator
table(fao$Item[is.na(fao$Value)])

# Examine missing values by year
table(fao$Year[is.na(fao$Value)])


# Examine missing values by indicator and year
table(fao$Item[is.na(fao$Value)],
      fao$Year[is.na(fao$Value)])

# Examine missing values by geographical area


sort(table(fao$Area[is.na(fao$Value)]), decreasing = TRUE)

sum(duplicated(fao))

# Check for duplicate country-year-indicator combinations
sum(duplicated(fao[, c("Area", "Year", "Item")]))


# Define EU-27 countries
eu_countries <- c(
  "Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus",
  "Czechia", "Denmark", "Estonia", "Finland", "France",
  "Germany", "Greece", "Hungary", "Ireland", "Italy",
  "Latvia", "Lithuania", "Luxembourg", "Malta",
  "Netherlands (Kingdom of the)", "Poland", "Portugal",
  "Romania", "Slovakia", "Slovenia", "Spain", "Sweden"
)

# Verify country names against FAOSTAT
setdiff(eu_countries, unique(fao$Area))

# Select primary research indicators
indicators <- c(
  "Cost of a healthy diet (CoHD)",
  "Prevalence of unaffordability (PUA)"
)

# Create analytical dataset
eu_data <- fao[
  fao$Area %in% eu_countries &
    fao$Item %in% indicators,
  c("Area", "Year", "Item", "Unit", "Value", "Flag")
]

# Assess data coverage
dim(eu_data)
table(eu_data$Item)
table(eu_data$Year)

# Examine measurement units by indicator
table(eu_data$Item, eu_data$Unit)

# Assess missing measurements by indicator
table(eu_data$Item, is.na(eu_data$Value))



# Retain internationally comparable cost estimates
# and prevalence of unaffordability

eu_data <- eu_data[
  eu_data$Unit %in% c("Int$ (PPP) per person per day", "%"),
]

# Separate the two indicators
cost <- eu_data[
  eu_data$Item == "Cost of a healthy diet (CoHD)",
  c("Area", "Year", "Value")
]

affordability <- eu_data[
  eu_data$Item == "Prevalence of unaffordability (PUA)",
  c("Area", "Year", "Value")
]

# Rename outcome variables
names(cost)[3] <- "cost_ppp"
names(affordability)[3] <- "unaffordability_pct"

# Verify uniqueness before merging
stopifnot(!anyDuplicated(cost[c("Area", "Year")]))
stopifnot(!anyDuplicated(affordability[c("Area", "Year")]))

# Merge indicators by country and year
eu_final <- merge(
  cost,
  affordability,
  by = c("Area", "Year"),
  all = TRUE
)

# Validate analytical dataset
dim(eu_final)
head(eu_final)
colSums(is.na(eu_final))


# Validate completeness and structure of the EU-27 panel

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