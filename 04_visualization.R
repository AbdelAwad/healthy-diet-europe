# Visualization of healthy diet costs and affordability
# EU-27 countries, 2017–2025

# Import analytical results
annual_trends <- read.csv("results/annual_trends.csv")
country_changes <- read.csv("results/country_changes.csv")

# Create output directory
dir.create("figures", showWarnings = FALSE)

# Define colour palette
navy <- "#17365D"
teal <- "#008C8C"
grey <- "#E5E7EB"

# Figure 1: Annual trends
png("figures/01_annual_trends.png",
    width = 3000, height = 1600, res = 250)

par(mfrow = c(1, 2),
    mar = c(5, 5, 4, 2),
    oma = c(3, 0, 3, 0),
    las = 1,
    bty = "n")

# Panel A: Healthy diet cost
plot(annual_trends$Year,
     annual_trends$cost_ppp,
     type = "n",
     xlab = "Year",
     ylab = "",
     main = "A. Cost of a healthy diet",
     ylim = c(2.5, 4.6),
     col.main = navy)

grid(nx = NA, ny = NULL, col = grey, lty = 1)

lines(annual_trends$Year,
      annual_trends$cost_ppp,
      type = "o", lwd = 3,
      pch = 19, col = navy)

mtext("Int$ (PPP) per person per day",
      side = 2, line = 3, las = 0)

# Panel B: Unaffordability
plot(annual_trends$Year,
     annual_trends$unaffordability_pct,
     type = "n",
     xlab = "Year",
     ylab = "",
     main = "B. Prevalence of unaffordability",
     ylim = c(8, 17),
     col.main = teal)

grid(nx = NA, ny = NULL, col = grey, lty = 1)

lines(annual_trends$Year,
      annual_trends$unaffordability_pct,
      type = "o", lwd = 3,
      pch = 19, col = teal)

mtext("Population unable to afford a healthy diet (%)",
      side = 2, line = 3, las = 0)

# Figure title and source
mtext("Healthy diet costs and affordability across the EU-27",
      outer = TRUE, side = 3, font = 2, cex = 1.3)

mtext("Source: FAOSTAT, July 2026 release. Unweighted country means.",
      outer = TRUE, side = 1, cex = 0.85)

dev.off()

# Figure 2: Country-level changes in healthy diet costs

ranking <- country_changes[order(country_changes$cost_change_pct), ]

ranking$Area[ranking$Area == "Netherlands (Kingdom of the)"] <- "Netherlands"

bar_colours <- ifelse(ranking$Area == "Germany", teal, navy)

png("figures/02_country_ranking.png",
    width = 2700, height = 3000, res = 250)

par(mar = c(5, 9, 5, 4),
    oma = c(2, 0, 0, 0),
    las = 1,
    bty = "n")

bars <- barplot(
  ranking$cost_change_pct,
  names.arg = ranking$Area,
  horiz = TRUE,
  col = bar_colours,
  border = NA,
  xlim = c(0, 100),
  space = 0.4,
  cex.names = 0.9,
  xlab = "Change in healthy diet cost (%)",
  main = "Increase in healthy diet costs across the EU-27",
  col.main = navy
)

text(
  x = ranking$cost_change_pct + 1,
  y = bars,
  labels = sprintf("%.1f%%", ranking$cost_change_pct),
  pos = 4,
  cex = 0.85,
  col = navy
)

mtext("2017–2025 | PPP-adjusted international dollars",
      side = 3, line = 0.5, cex = 0.9)

mtext("Source: FAOSTAT, July 2026 release.",
      outer = TRUE, side = 1, cex = 0.85)

dev.off()

# Figure 3: Changes in healthy diet costs and unaffordability

x <- country_changes$cost_change_pct
y <- country_changes$unaffordability_change_pp

correlation <- cor(x, y)
model <- lm(y ~ x)

png("figures/03_cost_affordability.png",
    width = 2800, height = 2000, res = 250)

par(mar = c(5, 6, 5, 3),
    oma = c(2, 0, 0, 0),
    las = 1,
    bty = "n")

plot(
  x, y,
  type = "n",
  xlim = c(30, 95),
  ylim = c(-40, 10),
  xlab = "Change in healthy diet cost (%)",
  ylab = "",
  main = "Changes in dietary costs and unaffordability",
  col.main = navy
)

grid(col = grey, lty = 1)

abline(h = 0, col = "grey50", lty = 2)
abline(model, col = teal, lwd = 2)

points(x, y, pch = 19, col = navy, cex = 1.3)

highlight <- country_changes$Area %in%
  c("Germany", "Slovakia", "Romania", "Bulgaria", "Ireland")

text(
  x[highlight], y[highlight],
  labels = country_changes$Area[highlight],
  pos = 3, cex = 0.85
)

mtext("Change in unaffordability (percentage points)",
      side = 2, line = 4, las = 0)

mtext("EU-27 countries, 2017–2025",
      side = 3, line = 0.5)

legend(
  "topleft",
  legend = sprintf("Pearson's r = %.2f", correlation),
  bty = "n"
)

mtext("Source: FAOSTAT, July 2026 release.",
      outer = TRUE, side = 1, cex = 0.85)

dev.off()

# Association between changes in cost and unaffordability

cor_test <- with(
  country_changes,
  cor.test(cost_change_pct, unaffordability_change_pp)
)

model <- lm(
  unaffordability_change_pp ~ cost_change_pct,
  data = country_changes
)

print(cor_test)
summary(model)
confint(model)