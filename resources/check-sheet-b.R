# Run from the project root: Rscript replication/check-sheet-b.R [local CSV]
# Hand calculations use base R. Model verification and plotting require did.
args <- commandArgs(trailingOnly = TRUE)
revision <- "50f4f183783d2344f85bc4f39bcbcc1b7eba6466"
source_url <- paste0("https://raw.githubusercontent.com/pedrohcgs/JEL-DiD/",
                     revision, "/data/county_mortality_data.csv")
raw <- read.csv(if (length(args)) args[1] else source_url)
years <- 2009:2019
state <- sub(".*(..)$", "\\1", raw$county)
pool <- raw[!state %in% c("DC", "DE", "MA", "NY", "VT"), ]
# Match the authors' complete-case restriction before balancing the panel.
fields <- c("county_code", "year", "crude_rate_20_64", "population_20_64",
            "population_20_64_white", "population_20_64_hispanic",
            "population_20_64_female", "unemp_rate", "poverty_rate", "median_income")
pool <- pool[complete.cases(pool[fields]) & pool$year %in% years, ]
stopifnot(!anyDuplicated(pool[c("county_code", "year")]))
panel <- pool[ave(pool$year, pool$county_code, FUN = length) == length(years), ]
base <- subset(panel, year == 2013)
panel$pop2013 <- base$population_20_64[match(panel$county_code, base$county_code)]
panel$G <- ifelse(is.na(panel$yaca) | panel$yaca > 2019, 0, panel$yaca)
panel$rate <- panel$crude_rate_20_64
base <- subset(panel, year == 2013)
print(table(base$G))
stopifnot(nrow(base) == 2604, nrow(panel) == 28644)
cohorts <- sort(unique(base$G[base$G > 0]))
cohort_pop <- tapply(base$pop2013, base$G, sum)

# Reuse exactly the same counties and weights at both endpoints of each contrast.
contrast <- function(g, t) {
  baseline <- g - 1
  d <- panel[panel$year %in% c(baseline, t), ]
  treated <- d$G == g
  control <- !treated & (d$G == 0 | d$G > max(t, baseline))
  rate <- function(group, year) {
    keep <- group & d$year == year
    weighted.mean(d$rate[keep], d$pop2013[keep])
  }
  m <- c(rate(treated, baseline), rate(treated, t),
         rate(control, baseline), rate(control, t))
  data.frame(g, t, e = t - g, controls = sum(control & d$year == t),
             treated_base = m[1], treated_end = m[2], control_base = m[3],
             control_end = m[4], att = (m[2] - m[1]) - (m[4] - m[3]),
             pop = unname(cohort_pop[as.character(g)]))
}
cells <- do.call(rbind, lapply(cohorts, function(g)
  do.call(rbind, lapply(years[abs(years - g) <= 5], function(t) contrast(g, t)))))
cells$share <- cells$pop / ave(cells$pop, cells$e, FUN = sum)
example <- subset(cells, g == 2015 & t == 2017)
print(example)
stopifnot(example$controls == 1362, round(example$att, 2) == 19.49)
print(subset(cells, e == 2, select = c(g, t, att, pop, share)))
manual <- vapply(-5:5, function(e) with(cells[cells$e == e, ], sum(att * share)),
                 numeric(1))

# Sheet B listing. Seed fixes bootstrap draws for repeatable bands.
set.seed(20240924)
fit <- did::att_gt(yname = "rate", tname = "year",
  idname = "county_code", gname = "G", data = panel,
  weightsname = "pop2013", control_group = "notyettreated",
  base_period = "universal", bstrap = TRUE, cband = TRUE)
profile <- did::aggte(fit, type = "dynamic", min_e = -5, max_e = 5)
idx <- match(paste(cells$g, cells$t), paste(fit$group, fit$t))
stopifnot(!anyNA(idx), max(abs(cells$att - fit$att[idx])) < 1e-8,
          all(profile$egt == -5:5), max(abs(manual - profile$att.egt)) < 1e-8)
print(data.frame(event_year = -5:5, cohorts = as.integer(table(cells$e)),
                 manual, model = profile$att.egt))
plot <- did::ggdid(profile)
if (length(args) >= 2) ggplot2::ggsave(args[2], plot, width = 8, height = 5)
