"use strict";

const methods = {
  A: ["Weighted two-by-two DiD", "Subtract the controls’ mean outcome change from the treated units’ mean change over the two selected dates. The coefficient on the treated indicator in a weighted regression of unit-level changes gives this difference."],
  AC: ["Doubly robust panel DiD", "Estimate the untreated outcome change conditional on baseline covariates and reweight comparable controls toward the treated covariate distribution. Under conditional parallel trends and overlap, the estimator is consistent if either working model is correctly specified."],
  B: ["Group-time ATT and event-study aggregation", "Estimate a separate treated-minus-control change for each adoption cohort and outcome year. Combine effects observed at the same time since adoption using cohort shares of the weighted treated population."],
  BC: ["Doubly robust group-time ATT and event-study aggregation", "Adjust each cohort-year comparison using covariates measured before exposure, then aggregate the adjusted effects at each horizon. Check overlap separately within the eligible control group for each comparison."]
};
const references = {
  survey: ["Baker et al. (2026), Difference-in-Differences Designs: A Practitioner’s Guide, §3", "https://doi.org/10.1257/jel.20251650"],
  dr: ["Sant’Anna & Zhao (2020), Doubly robust difference-in-differences estimators", "https://doi.org/10.1016/j.jeconom.2020.06.003"],
  group: ["Callaway & Sant’Anna (2021), Difference-in-Differences with multiple time periods", "https://doi.org/10.1016/j.jeconom.2020.12.001"]
};
function estimationScript(code) {
  const staggered = code.startsWith("B");
  const adjusted = code.endsWith("C");
  const start = Number(study.baseline);
  const end = Number(study.end);
  const header = [
    "# Run from the folder containing your prepared panel.csv.",
    "# One row per unit and year. Use a balanced annual panel and fixed positive weights.",
    'd <- read.csv("panel.csv")',
    "set.seed(20240924)",
    "baseline <- "+start, "outcome_year <- "+end,
    'required <- c("id", "year", "y", "w", "cluster", "'+(staggered?"G":"treated")+'")',
    'stopifnot(all(required %in% names(d)), !anyNA(d[required]),',
    '          !anyDuplicated(d[c("id", "year")]), all(d$w > 0),',
     '          all(c(baseline, outcome_year) %in% d$year))',
    'constant <- function(x) length(unique(x)) == 1L',
    'stopifnot(all(tapply(d$w, d$id, constant)), all(tapply(d$cluster, d$id, constant)),',
    '          all(tapply(d$'+(staggered?"G":"treated")+', d$id, constant)),',
    '          length(unique(d$cluster)) > 1L)'
  ];
  if(adjusted) header.push(
    'covariates <- grep("^x_", names(d), value = TRUE)',
    'if (!length(covariates)) stop("Add the baseline covariates selected in your brief as x_ columns.")',
    'X <- reformulate(covariates)');
  if(staggered){
    header.push(
      '# Supply the target adoption year and your comparison rule as command-line arguments.',
      'args <- commandArgs(trailingOnly = TRUE)',
      'if (length(args) != 2) stop("Supply adoption year and control rule.")',
      'g <- as.integer(args[1])',
      'controls <- match.arg(args[2], c("notyettreated", "nevertreated"))',
      'stopifnot(g %in% d$G, g == baseline + 1, outcome_year >= g)',
      'fit <- did::att_gt(yname = "y", tname = "year", idname = "id",',
      '  gname = "G", data = d, control_group = controls, weightsname = "w",',
      '  base_period = "universal", clustervars = "cluster",',
      '  xformla = '+(adjusted?"X":"~1")+', est_method = "'+(adjusted?"dr":"reg")+'", bstrap = TRUE, biters = 25000)',
      'i <- which(fit$group == g & fit$t == outcome_year)',
      'stopifnot(length(i) == 1, is.finite(fit$att[i]))',
      'profile <- did::aggte(fit, type = "dynamic")',
      'j <- match(outcome_year - g, profile$egt)',
      'result <- data.frame(target = c("Cohort-year ATT", "Event-time ATT"),',
      '  estimate = c(fit$att[i], profile$att.egt[j]),',
      '  se = c(fit$se[i], profile$se.egt[j]))');
  } else {
    header.push(
      '# Preselect the target cohort and eligible controls. treated = 1 or 0.',
      'pre <- subset(d, year == baseline)',
      'post <- subset(d, year == outcome_year)',
      'stopifnot(setequal(pre$id, post$id), all(pre$treated %in% 0:1),',
      '          length(unique(pre$treated)) == 2)',
      'post <- post[match(pre$id, post$id), ]');
    if(adjusted) header.push(
      '# Code the selected endpoints as periods 1 and 2 for the two-period fit.',
      'pre$period <- 1L', 'post$period <- 2L',
      'paired <- rbind(pre, post)', 'paired$group <- 2L * paired$treated',
      'fit <- did::att_gt(yname = "y", tname = "period", idname = "id",',
      '  gname = "group", data = paired, xformla = X, est_method = "dr",',
      '  base_period = "universal", weightsname = "w", clustervars = "cluster", biters = 25000)',
      'i <- which(fit$t == 2L)', 'result <- data.frame(estimate = fit$att[i], se = fit$se[i])');
    else header.push(
      'pre$change <- post$y - pre$y',
      'fit <- lm(change ~ treated, data = pre, weights = w)',
      'V <- sandwich::vcovCL(fit, cluster = pre$cluster)',
      'result <- data.frame(estimate = unname(coef(fit)["treated"]),',
      '                     se = sqrt(V["treated", "treated"]))');
  }
  header.push('result$lower95 <- result$estimate - qnorm(.975) * result$se',
    'result$upper95 <- result$estimate + qnorm(.975) * result$se',
    'print(result, row.names = FALSE)');
  return header.join("\n")+"\n";
}
function estimationPlan(code) {
  const staggered=code.startsWith("B"), adjusted=code.endsWith("C");
  const [name,why]=methods[code];
  const refs=(staggered?["group"]:["survey"]).concat(adjusted?["dr"]:[]);
  const refLinks=refs.map(k=>'<a href="'+references[k][1]+'">'+references[k][0]+'</a>').join("<br>");
  const target=staggered?"Report the cohort-year ATT and the average at the corresponding event time. Count the cohorts represented at that horizon.":"Report the average treatment effect on the treated (ATT) over the selected baseline-to-outcome comparison.";
  const command="Rscript estimate.R"+(staggered?" "+(Number(study.baseline)+1)+" notyettreated":"");
  return `<section class="worked estimation"><h3>${name}</h3>
    <p>${why}</p><p><strong>Your estimand.</strong> ${target} Outcome: ${esc(study.outcome)}. Cohort: ${esc(study.cohort)}. Compare ${esc(study.baseline)} with ${esc(study.end)} using ${esc(study.controls)}.</p>
    <details><summary>Prepare your data and run the estimator</summary>
    <p>Save a balanced annual panel as <code>panel.csv</code>. Use numeric unit ID <code>id</code>, calendar <code>year</code>, outcome <code>y</code>, fixed target weight <code>w</code> (1 for equal weights), and <code>cluster</code> for the level of shared shocks. For a state policy, consider dependence within states.</p>
    <p>${staggered?"Keep the eligible cohort histories. Set G to first adoption year and zero for units untreated through the sample. This implementation uses the year before adoption as baseline. Select notyettreated to include eligible future adopters, or nevertreated to use only controls untreated through the sample. Exclude groups affected by anticipation.":"Keep the selected cohort and controls eligible through the outcome date. Code treated as 1 for the target cohort and 0 for controls at both dates."}
    ${adjusted?"Name your prespecified covariate columns with the prefix x_. The panel estimator takes their values at the comparison baseline. Inspect propensity-score support and the largest control weights.":""}</p>
    <p>Install the R package <code>${code==="A"?"sandwich":"did"}</code>. Save the script beside your CSV and run <code>${command}</code>. It prints estimates, standard errors and pointwise 95% intervals.</p>
    <pre tabindex="0"><code>${esc(estimationScript(code))}</code></pre></details>
    <button class="primary" id="download-analysis">Download R estimator</button>
    <h3>Method reference</h3><p>${refLinks}</p></section>`;
}
