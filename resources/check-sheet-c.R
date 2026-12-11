# Run from the project root: Rscript replication/check-sheet-c.R [local CSV]
# Requires did. Optional second argument: PDF path for the overlap plot.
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


d <- subset(panel, year %in% 2013:2014)
d$G <- ifelse(d$expansion2014, 2014, 0)
X <- ~ I(population_20_64_female / population_20_64) +
  I(population_20_64_white / population_20_64) +
  I(population_20_64_hispanic / population_20_64) +
  unemp_rate + poverty_rate + median_income
estimate <- function(method) {
  fit <- did::att_gt(yname = "rate", tname = "year",
    idname = "county_code", gname = "G", data = d, xformla = X,
    weightsname = "pop2013", control_group = "nevertreated",
    base_period = "universal", est_method = method)
  fit$att[fit$t == 2014]
}
set.seed(20240924)
estimates <- sapply(c("reg", "ipw", "dr"), estimate)
print(estimates, digits = 10)
stopifnot(all(round(estimates, 2) == c(-3.46, -3.84, -3.76)))

# Figure 1's weighted logit, fitted once per county with pre-policy covariates.
b <- subset(d, year == 2013)
z <- b$expansion2014
w <- b$pop2013
model <- glm(update(X, expansion2014 ~ .), data = b, weights = pop2013 / mean(pop2013),
             family = quasibinomial("logit"), start = rep(0, ncol(model.matrix(X, b))))
stopifnot(model$converged)
p <- fitted(model)
control_range <- range(p[!z])
outside <- z & (p < control_range[1] | p > control_range[2])
print(rbind(treated = range(p[z]), control = control_range))
cat("Treated outside control range: counties, share of treated population\n")
print(c(sum(outside), sum(w[outside]) / sum(w[z])))
cat("Above score 0.9: treated and control counties, respective population shares\n")
print(c(sum(z & p > .9), sum(!z & p > .9),
        weighted.mean(p[z] > .9, w[z]), weighted.mean(p[!z] > .9, w[!z])))

# Combined control weights for the ATT, normalized within controls.
cw <- w[!z] * p[!z] / (1 - p[!z])
post <- subset(d, year == 2014)
change <- post$rate[match(b$county_code, post$county_code)] - b$rate
unadjusted <- weighted.mean(change[z], w[z]) - weighted.mean(change[!z], w[!z])
untrimmed <- weighted.mean(change[z], w[z]) - weighted.mean(change[!z], cw)
trim <- p[!z] >= 0.995
print(c(trimmed_controls = sum(trim), untrimmed_estimate = untrimmed))
cw[trim] <- 0
manual_ipw <- weighted.mean(change[z], w[z]) - weighted.mean(change[!z], cw)
print(c(unadjusted = unadjusted, manual_ipw = manual_ipw))
stopifnot(abs(manual_ipw - estimates["ipw"]) < 1e-5)
concentration <- function(weights) {
  share <- weights / sum(weights)
  c(effective_n = 1 / sum(share^2), largest_share = max(share),
    top10_share = sum(head(sort(share, decreasing = TRUE), 10)))
}
print(rbind(population_only = concentration(w[!z]), adjusted = concentration(cw)))
# Standardize with the same pooled, population-weighted baseline SD before and after.
covariates <- model.matrix(X, b)[, -1]
balance <- apply(covariates, 2, function(x) {
  mt <- weighted.mean(x[z], w[z])
  mc <- weighted.mean(x[!z], w[!z])
  sd0 <- sqrt((weighted.mean((x[z] - mt)^2, w[z]) +
               weighted.mean((x[!z] - mc)^2, w[!z])) / 2)
  c(before = (mt - mc) / sd0, after = (mt - weighted.mean(x[!z], cw)) / sd0)
})
print(t(balance), digits = 3)

if (length(args) >= 2) {
  breaks <- seq(0, 1, by = .05)
  bin <- cut(p, breaks, include.lowest = TRUE)
  mass <- function(group) as.numeric(tapply(w[group], bin[group], sum, default = 0)) /
    sum(w[group]) * 100
  series <- cbind(mass(z), mass(!z))
  pdf(args[2], width = 8, height = 4.7)
  par(mar = c(4.5, 4.8, 3.7, 1))
  plot(NA, xlim = c(0, 1), ylim = c(0, max(series) * 1.15), bty = "l",
       xlab = "Estimated probability of 2014 expansion",
       ylab = "Share of group adult population (%)",
       main = "Baseline overlap in the Medicaid comparison")
  colors <- c("#185950", "#BA1826")
  for (j in 1:2) lines(rep(breaks, each = 2)[-c(1, 2 * length(breaks))],
                       rep(series[, j], each = 2), col = colors[j], lwd = 2, lty = j)
  legend("topleft", c("2014 expansion", "Controls"), col = colors, lty = 1:2,
         lwd = 2, bty = "n", cex = .85)
  dev.off()
}
