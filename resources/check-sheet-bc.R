# Run with Rscript replication/check-sheet-bc.R [path/to/county_mortality_data.csv]
args <- commandArgs(trailingOnly = TRUE)
csv <- if (length(args)) args[1] else paste0(
  "https://raw.githubusercontent.com/pedrohcgs/JEL-DiD/",
  "50f4f183783d2344f85bc4f39bcbcc1b7eba6466/data/county_mortality_data.csv")
raw <- read.csv(csv)
excluded <- c("District of Columbia", "Delaware", "Massachusetts", "New York", "Vermont")
panel <- subset(raw, !state %in% excluded & year %in% 2009:2019)
fields <- c("county_code", "year", "crude_rate_20_64", "population_20_64",
            "population_20_64_female", "population_20_64_white",
            "population_20_64_hispanic", "unemp_rate", "poverty_rate", "median_income")
panel <- panel[complete.cases(panel[fields]), ]
stopifnot(!anyDuplicated(panel[c("county_code", "year")]))
panel <- panel[ave(panel$year, panel$county_code, FUN = length) == 11, ]
baseline <- subset(panel, year == 2013)
panel$pop2013 <- baseline$population_20_64[match(panel$county_code, baseline$county_code)]
panel$G <- ifelse(is.na(panel$yaca) | panel$yaca > 2019, 0, panel$yaca)
panel$rate <- panel$crude_rate_20_64
stopifnot(nrow(panel) == 28644, nrow(baseline) == 2604)
X <- ~ I(population_20_64_female / population_20_64) +
  I(population_20_64_white / population_20_64) +
  I(population_20_64_hispanic / population_20_64) +
  unemp_rate + poverty_rate + median_income

set.seed(20240924)
fit <- did::att_gt(yname = "rate", tname = "year", idname = "county_code",
  gname = "G", data = panel, weightsname = "pop2013", control_group = "notyettreated",
  base_period = "universal", clustervars = "county_code",
  bstrap = TRUE, biters = 25000, cband = TRUE, xformla = X, est_method = "dr")
profile <- did::aggte(fit, type = "dynamic", min_e = -5, max_e = 5)
cohort_effect <- fit$att[fit$group == 2015 & fit$t == 2017]
year_two <- profile$att.egt[profile$egt == 2]

# Check the weighted average using one population observation per treated county.
i <- fit$t - fit$group == 2
groups <- fit$group[i]
pop <- with(subset(panel, year == 2013), tapply(pop2013, G, sum))
share <- unname(prop.table(pop[as.character(groups)]))
print(data.frame(cohort = groups, outcome_year = fit$t[i], estimate = fit$att[i],
                 share, contribution = share * fit$att[i]), digits = 8)
# Pointwise Wald intervals using the county-clustered multiplier-bootstrap SEs.
est <- c(cohort_2015_in_2017 = cohort_effect, event_year_two = year_two)
se <- c(fit$se[fit$group == 2015 & fit$t == 2017], profile$se.egt[profile$egt == 2])
stopifnot(length(se) == 2, all(is.finite(se)), all(se > 0))
print(data.frame(estimate = est, se, lower = est - qnorm(.975) * se,
                 upper = est + qnorm(.975) * se), digits = 8)
stopifnot(abs(sum(share * fit$att[i]) - year_two) < 1e-8,
          round(cohort_effect, 2) == 17.68, round(year_two, 2) == -2.73)

# For each cell, compare fitted baseline scores within the eligible sample.
for (g in groups) {
  b <- subset(panel, year == g - 1 & (G == g | G == 0 | G > g + 2))
  treated <- b$G == g
  logit <- glm(update(X, treated ~ .), data = b, family = quasibinomial(),
               weights = pop2013 / mean(pop2013), start = rep(0, 7))
  stopifnot(logit$converged)
  score <- fitted(logit)
  limits <- range(score[!treated])
  outside <- score[treated] < limits[1] | score[treated] > limits[2]
  print(c(cohort = g, treated = sum(treated), controls = sum(!treated),
          pct_treated_pop_outside = 100 * weighted.mean(outside, b$pop2013[treated])))
}
