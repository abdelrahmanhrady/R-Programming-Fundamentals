# Run this from the final_project folder.
# Install jsonlite once if needed: install.packages("jsonlite")

life_raw <- jsonlite::fromJSON("data/life_expectancy.json", flatten = TRUE)[[2]]
gdp_raw <- jsonlite::fromJSON("data/gdp_per_capita.json", flatten = TRUE)[[2]]
economies <- jsonlite::fromJSON("data/economies.json", flatten = TRUE)[[2]]

# Check the size, year, and country codes in both files.
for (data in list(life_raw, gdp_raw)) {
  print(dim(data))
  str(data[c("countryiso3code", "date", "value")])
  print(table(data$date, useNA = "ifany"))
  print(sum(duplicated(data[c("countryiso3code", "date")])))
}

# The API also returns regional and income-group totals.
valid_codes <- economies$id[economies$region.value != "Aggregates"]
stopifnot(!anyNA(valid_codes), !anyDuplicated(valid_codes))

columns <- c("countryiso3code", "country.value", "date", "value")
life_rows <- life_raw$date == "2022" & life_raw$countryiso3code %in% valid_codes
gdp_rows <- gdp_raw$date == "2022" & gdp_raw$countryiso3code %in% valid_codes
life <- life_raw[life_rows, columns]
gdp <- gdp_raw[gdp_rows, columns]
names(life) <- c("code", "economy", "year", "life_years")
names(gdp) <- c("code", "economy", "year", "gdp_per_person")

stopifnot(!anyDuplicated(life[c("code", "year")]),
          !anyDuplicated(gdp[c("code", "year")]))

# Both sources use the same economy code and year.
joined <- merge(life, gdp[c("code", "year", "gdp_per_person")],
                by = c("code", "year"))
matched <- complete.cases(joined[c("life_years", "gdp_per_person")])
unusual <- with(joined, matched & (!is.finite(life_years) |
                  !is.finite(gdp_per_person) | life_years <= 0 |
                  life_years > 120 | gdp_per_person <= 0))
analysis_data <- joined[matched & !unusual, ]
analysis_data$log_gdp <- log2(analysis_data$gdp_per_person)

print(c(life_raw = nrow(life_raw), gdp_raw = nrow(gdp_raw),
        life_economies = nrow(life), gdp_economies = nrow(gdp),
        joined = nrow(joined), missing_life = sum(is.na(joined$life_years)),
        missing_gdp = sum(is.na(joined$gdp_per_person)),
        missing_either = sum(!matched), unusual = sum(unusual),
        used = nrow(analysis_data)))
print(summary(analysis_data[c("life_years", "gdp_per_person")]))

# On a log base 2 scale, one unit is a doubling of GDP per person.
fit <- lm(life_years ~ log_gdp, data = analysis_data)
fit_summary <- summary(fit)
fit_ci <- confint(fit)["log_gdp", ]
print(fit_summary)
print(fit_ci)

# Check which economy has the most influence on the fitted line.
most_influential <- which.max(cooks.distance(fit))
fit_without_one <- lm(life_years ~ log_gdp,
                      data = analysis_data[-most_influential, ])

plot_distributions <- function() {
  old <- par(mfrow = c(1, 2), mar = c(4, 4, 2, 1))
  on.exit(par(old))
  hist(analysis_data$life_years, main = "Life expectancy",
       xlab = "Years", ylab = "Economies", col = "lightblue")
  hist(analysis_data$gdp_per_person / 1000, main = "GDP per person",
       xlab = "Thousands of 2021 international dollars", ylab = "Economies",
       col = "lightblue", cex.lab = 0.8)
}

plot_relationship <- function() {
  ticks <- c(1000, 2000, 5000, 10000, 20000, 50000, 100000)
  plot(life_years ~ log_gdp, data = analysis_data, xaxt = "n",
       xlab = "GDP per person (2021 international dollars, log scale)",
       ylab = "Life expectancy (years)", pch = 19, col = "steelblue")
  axis(1, at = log2(ticks), labels = format(ticks, big.mark = ",", trim = TRUE))
  abline(fit, col = "firebrick", lwd = 2)
}

plot_diagnostics <- function() {
  old <- par(mfrow = c(1, 2), mar = c(4, 4, 2, 1))
  on.exit(par(old))
  plot(fitted(fit), resid(fit), pch = 19, col = "steelblue",
       xlab = "Fitted life expectancy (years)", ylab = "Residual (years)")
  abline(h = 0, lty = 2)
  lines(lowess(fitted(fit), resid(fit)), col = "firebrick", lwd = 2)
  qqnorm(rstandard(fit), main = "Normal Q-Q plot", pch = 19, col = "steelblue")
  qqline(rstandard(fit), col = "firebrick", lwd = 2)
}

if (sys.nframe() == 0) {
  plot_distributions()
  plot_relationship()
  plot_diagnostics()
}
