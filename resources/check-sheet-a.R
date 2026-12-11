# Run from the project root: Rscript replication/check-sheet-a.R [local CSV]
# Point estimates use base R. Figure 3 inference also requires the did package.
args <- commandArgs(trailingOnly = TRUE)
revision <- "50f4f183783d2344f85bc4f39bcbcc1b7eba6466"
source_url <- paste0("https://raw.githubusercontent.com/pedrohcgs/JEL-DiD/",
                     revision, "/data/county_mortality_data.csv")
raw <- read.csv(if (length(args)) args[1] else source_url)
years <- 2009:2019
state <- sub(".*(..)$", "\\1", raw$county)
pool <- raw[!state %in% c("DC", "DE", "MA", "NY", "VT") &
            (is.na(raw$yaca) | raw$yaca == 2014 | raw$yaca > 2019), ]
# Match the authors' complete-case restriction before balancing the panel.
fields <- c("county_code", "year", "crude_rate_20_64", "population_20_64",
            "population_20_64_white", "population_20_64_hispanic",
            "population_20_64_female", "unemp_rate", "poverty_rate", "median_income")
pool <- pool[complete.cases(pool[fields]) & pool$year %in% years, ]
stopifnot(!anyDuplicated(pool[c("county_code", "year")]))
panel <- pool[ave(pool$year, pool$county_code, FUN = length) == length(years), ]
base <- subset(panel, year == 2013)
panel$pop2013 <- base$population_20_64[match(panel$county_code, base$county_code)]
panel$expansion2014 <- panel$yaca %in% 2014
panel$rate <- panel$crude_rate_20_64
stopifnot(sum(base$yaca %in% 2014) == 978, nrow(base) == 2200)

# Table 2
cells <- with(subset(panel, year %in% 2013:2014),
              tapply(seq_along(rate), list(year, expansion2014),
                     function(i) weighted.mean(rate[i], pop2013[i])))
colnames(cells) <- c("Comparison", "Expansion")
print(cells, digits = 10)
print(apply(cells, 2, diff), digits = 10)

# Sheet A listing, with a universal 2013 baseline.
gap <- vapply(years, function(y) {
  d <- subset(panel, year == y)
  treated <- d$expansion2014
  with(d, weighted.mean(rate[treated], pop2013[treated]) -
          weighted.mean(rate[!treated], pop2013[!treated]))
}, numeric(1))
results <- data.frame(year = years, event_year = years - 2014,
                      estimate = gap - gap[years == 2013])
print(results, row.names = FALSE)
stopifnot(round(results$estimate[years == 2014], 1) == -2.6)

# Independent check against the authors' Figure 3 model and bootstrap settings.
panel$treat_year <- ifelse(panel$expansion2014, 2014, 0)
set.seed(20240924)
fit <- did::att_gt(yname = "rate", tname = "year", idname = "county_code",
                   gname = "treat_year", data = panel, panel = TRUE,
                   weightsname = "pop2013", control_group = "nevertreated",
                   base_period = "universal", est_method = "reg",
                   bstrap = TRUE, cband = TRUE, biters = 25000)
# The replication script bootstraps the restricted windows before the full profile.
es_early <- did::aggte(fit, type = "dynamic", min_e = -5, max_e = 0, biters = 25000)
es_post <- did::aggte(fit, type = "dynamic", min_e = 0, max_e = 5, biters = 25000)
cat("Post-period estimate and bootstrap SE:", es_post$overall.att, es_post$overall.se, "\n")
es <- did::aggte(fit, type = "dynamic", biters = 25000)
stopifnot(identical(as.numeric(es$egt), as.numeric(results$event_year)),
          max(abs(es$att.egt - results$estimate)) < 1e-8)
summary(es)
