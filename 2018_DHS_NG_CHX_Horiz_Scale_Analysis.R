# --------------------------------------------------
# Nigeria CHX 2018 DHS coverage trend, equity analyses
# Jim Ricca. 05 Dec 2026
# Run from the repository root. Restricted survey files in data_restricted/
# Latest birth, newborns ages 0–24 months inclusive
# Cohort membership uses birth month
# --------------------------------------------------
# 1. Load packages and configure input and output.
pkgs <- c("haven", "dplyr", "tibble", "survey", "ggplot2", "scales")
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly=TRUE)]
if (length(missing_pkgs)) stop("Install required packages: ", paste(missing_pkgs, collapse=", "))
suppressPackageStartupMessages({library(dplyr); library(tibble); library(survey)})
options(survey.lonely.psu="adjust", width=1000, max.print=.Machine$integer.max,
        na.print="NA", tibble.print_max=Inf, tibble.width=Inf)
survey_label <- "2018 DHS"
prefix <- "NG_CHX_2018_DHS"
project_dir <- "."
data_dir <- file.path(project_dir, "data_restricted")
outdir <- file.path(project_dir, "R_outputs", "2018DHS outputs")
if (!dir.exists(outdir)) dir.create(outdir, recursive=TRUE)
# Read the Births Recode file from the downloaded 2018 DHS dataset folders.
input_file <- file.path(data_dir, "Nigeria 2018DHS Datasets", "NGBR7BDT", "NGBR7BFL.DTA")
if (!file.exists(input_file)) stop("Input file not found: ", input_file)
cat("\nInput file: ", input_file, "\nOutputs: ", outdir, "\n", sep="")

emit <- function(x, name) {
  x <- as.data.frame(x, stringsAsFactors=FALSE)
  cat("\n", survey_label, " | ", name, "\n", sep="")
  print(x, row.names=FALSE, digits=10, max=.Machine$integer.max, na.print="NA")
  write.csv(x, file.path(outdir, paste0(prefix, "_", name, ".csv")),
            row.names=FALSE, na="", fileEncoding="UTF-8")
  invisible(x)
}
num <- function(x) suppressWarnings(as.numeric(as.character(haven::zap_labels(x))))
raw_text <- function(x) toupper(trimws(as.character(haven::zap_labels(x))))
yes_chx <- function(x) {
  lab <- toupper(as.character(haven::as_factor(x)))
  raw_text(x) %in% c("A", "1", "YES", "Y") |
    (!is.na(lab) & grepl("CHLORHEX|CHX|^YES$", lab))
}
need <- function(data, vars) {
  absent <- setdiff(vars, names(data))
  if (length(absent)) stop("Missing source variables: ", paste(absent, collapse=", "))
}
state_names <- c("Abia","Adamawa","Akwa Ibom","Anambra","Bauchi","Bayelsa",
  "Benue","Borno","Cross River","Delta","Ebonyi","Edo","Ekiti","Enugu",
  "Gombe","Imo","Jigawa","Kaduna","Kano","Katsina","Kebbi","Kogi","Kwara",
  "Lagos","Nasarawa","Niger","Ogun","Ondo","Osun","Oyo","Plateau","Rivers",
  "Sokoto","Taraba","Yobe","Zamfara","FCT Abuja")
state_abbr <- c("ABI","ADA","AKI","ANA","BAU","BAY","BEN","BOR","CRS","DEL",
  "EBO","EDO","EKI","ENU","GOM","IMO","JIG","KAD","KAN","KAT","KEB","KOG",
  "KWA","LAG","NAS","NIG","OGU","OND","OSU","OYO","PLA","RIV","SOK","TAR",
  "YOB","ZAM","FCT")
normalize_state <- function(x) {
  z <- trimws(as.character(haven::as_factor(x)))
  key <- function(a) gsub("[^a-z]", "", tolower(a))
  z[key(z) %in% c("abuja", "fct", "fctabuja", "abujafct",
                  "federalcapitalterritory", "federalcapitalterritoryabuja")] <- "FCT Abuja"
  state_names[match(key(z), key(state_names))]
}
wealth_levels <- c("Q1 Poorest","Q2 Poorer","Q3 Middle","Q4 Richer","Q5 Richest")

# 2. Read eligible births and derive CHX, predictors, and survey variables.
raw <- haven::read_dta(input_file)
need(raw, c("bidx","b19","b3","m15","m14","v190","v106","v201","v012",
            "v025","sstate","v005","v021","v022","v024"))
chx_vars <- c("s434h","s434ia","s434k")
if (all(paste0(chx_vars,"_1") %in% names(raw))) chx_vars <- paste0(chx_vars,"_1")
need(raw, chx_vars)
eligible <- !is.na(num(raw$bidx)) & num(raw$bidx)==1 &
  !is.na(num(raw$b19)) & num(raw$b19)>=0 & num(raw$b19)<=24
d <- raw[eligible, ]
h <- num(d[[chx_vars[1]]]); a <- num(d[[chx_vars[2]]]); k <- num(d[[chx_vars[3]]])
# Retain the source CHX rule, including codes 8/9 as non-use in both follow-ups.
d <- d %>% mutate(
  chx_use=case_when(h==0 ~ 0, h==1 & (a==1 | k==1) ~ 1,
    h==1 & a %in% c(0,8,9) & k %in% c(0,8,9) ~ 0, TRUE ~ NA_real_),
  place_del=case_when(num(m15) %in% c(11,12,96) ~ "Non-facility",
    num(m15) %in% c(21,22,23,26) ~ "Public",
    num(m15) %in% c(31,32,33,36) ~ "Private", TRUE ~ NA_character_),
  stratum=interaction(num(v024), num(v022), drop=TRUE))

d <- d %>% mutate(
  wealth_quintile=wealth_levels[match(num(v190), 1:5)],
  educ_cat=case_when(num(v106)==0 ~ "None", num(v106)==1 ~ "Primary",
    num(v106)==2 ~ "Secondary", num(v106)==3 ~ "Higher", TRUE ~ NA_character_),
  birth_cat=case_when(num(v201)==1 ~ "1", num(v201) %in% 2:3 ~ "2-3",
    num(v201) %in% 4:5 ~ "4-5", num(v201)>=6 & num(v201)<90 ~ "6+", TRUE ~ NA_character_),
  age_cat=case_when(num(v012) %in% 15:19 ~ "<20", num(v012) %in% 20:34 ~ "20-34",
    num(v012) %in% 35:49 ~ "35+", TRUE ~ NA_character_),
  residence=case_when(num(v025)==1 ~ "Urban", num(v025)==2 ~ "Rural", TRUE ~ NA_character_),
  anc_cat=case_when(num(m14)==0 ~ "0", num(m14) %in% 1:3 ~ "1-3",
    num(m14) %in% 4:90 ~ "4+", TRUE ~ NA_character_),
  state_name=normalize_state(sstate), birth_cmc=num(b3), wt=num(v005)/1e6, psu=num(v021))
source_vars <- c(chx_vars,"m15","m14","v190","v106","v201","v012",
                 "v025","sstate","b3","v005","v021","v022")

# 3. Tabulate missingness before exclusions and the manuscript sample flow.
d$birth_cmc[!is.finite(d$birth_cmc) | d$birth_cmc != floor(d$birth_cmc) |
              d$birth_cmc <= 0] <- NA_real_
d$birth_year <- floor((d$birth_cmc-1)/12)+1900
d$birth_month <- (d$birth_cmc-1) %% 12 + 1
d$birth_cohort <- ifelse(is.na(d$birth_cmc), NA_character_,
  paste(d$birth_year, ifelse(d$birth_month<=6, "Jan-Jun", "Jul-Dec")))
d$cohort_num <- 2*d$birth_year + as.integer(d$birth_month>6)
predictor_levels <- list(place_del=c("Non-facility","Private","Public"),
  anc_cat=c("0","1-3","4+"), wealth_quintile=wealth_levels,
  educ_cat=c("None","Primary","Secondary","Higher"), residence=c("Rural","Urban"),
  birth_cat=c("1","2-3","4-5","6+"), age_cat=c("<20","20-34","35+"))
for (v in names(predictor_levels)) d[[v]] <- factor(d[[v]], levels=predictor_levels[[v]])
d$state_name <- factor(d$state_name, levels=state_names)
d$valid_design <- !is.na(d$psu) & !is.na(d$stratum) & is.finite(d$wt) & d$wt>0
analytic_vars <- c("chx_use",names(predictor_levels),"state_name","birth_cmc","wt","psu","stratum")
missing_rows <- function(dat, vars, stage) bind_rows(lapply(vars, function(v) {
  bad <- is.na(dat[[v]])
  if (v=="wt") bad <- bad | !is.finite(dat[[v]]) | dat[[v]]<=0
  tibble(stage=stage, variable=v, denominator_unweighted=nrow(dat),
    missing_or_invalid_n=sum(bad), observed_n=sum(!bad),
    missing_or_invalid_pct=if(nrow(dat)) 100*mean(bad) else NA_real_)
}))
base_flag <- d$valid_design & !is.na(d$chx_use)
missingness <- bind_rows(
  missing_rows(raw[eligible, ], source_vars, "Source items: eligible births; NA only"),
  missing_rows(d, analytic_vars, "Derived variables: eligible births"),
  missing_rows(d[base_flag, ], analytic_vars, "Derived variables: CHX analysis sample"))
emit(missingness, "manuscript_table1_missingness_diagnostic")
flow <- tibble(stage=c("Records in source file", "Eligible most recent births",
  "Eligible births missing CHX", "Eligible births with invalid survey design",
  "CHX plus valid design (national sample)", "Complete across all analytic variables"),
  n=c(nrow(raw), nrow(d), sum(is.na(d$chx_use)), sum(!d$valid_design),
      sum(base_flag), sum(base_flag & complete.cases(d[, analytic_vars]))))
emit(flow, "manuscript_table1_sample_flow")
# Exclusion counts overlap; source-item NA counts include questionnaire skips.
if (!any(base_flag)) stop("No eligible records with known CHX and valid survey design.")
# Construct design before outcome exclusion to retain domain variance estimation.
design_all <- svydesign(ids=~psu, strata=~stratum, weights=~wt,
                       data=d[d$valid_design, ], nest=TRUE)
des <- subset(design_all, !is.na(chx_use))
coverage <- function(dd) {
  x <- dd$variables$chx_use
  if (!length(x)) return(tibble(estimate=NA_real_, ci_lo=NA_real_, ci_hi=NA_real_,
    numerator_unweighted=0L, denominator_unweighted=0L, unweighted_pct=NA_real_,
    ci_note="No observations"))
  p <- as.numeric(coef(svymean(~chx_use, dd)))
  ci <- c(NA_real_, NA_real_)
  note <- "Logit 95% CI"
  if (p>0 && p<1) {
    z <- svyciprop(~chx_use, dd, method="logit", level=.95, na.rm=TRUE)
    ci <- as.numeric(confint(z))
  } else note <- "Boundary estimate: finite logit CI unavailable"
  tibble(estimate=p, ci_lo=ci[1], ci_hi=ci[2], numerator_unweighted=sum(x==1),
    denominator_unweighted=length(x), unweighted_pct=100*mean(x), ci_note=note)
}
pct_table <- function(x) x %>% mutate(chx_pct=100*estimate,
  ci_lo_pct=100*ci_lo, ci_hi_pct=100*ci_hi) %>%
  select(-estimate,-ci_lo,-ci_hi)

# 4. Estimate coverage and endpoint ratios/gaps with joint design-based 95% CIs.
# Difference CIs use the t scale; ratio CIs use the log scale and full covariance.
scalar_ci <- function(statistic, df, scale=1, exponentiate=FALSE) {
  b <- as.numeric(coef(statistic))
  se <- as.numeric(SE(statistic))
  transform <- if (exponentiate) exp else function(x) scale*x
  valid <- length(b)==1L && length(se)==1L && is.finite(b) &&
    is.finite(se) && se>=0 && !is.na(df) && df>0
  if (!valid) return(tibble(estimate=transform(b), ci_lo=NA_real_,
    ci_hi=NA_real_, p_value=NA_real_))
  critical <- qt(.975, df=df)
  p <- if (se>0) 2*pt(abs(b/se), df=df, lower.tail=FALSE) else if (b==0) 1 else 0
  tibble(estimate=transform(b), ci_lo=transform(b-critical*se),
    ci_hi=transform(b+critical*se), p_value=p)
}
proportion_ci <- function(dd, variable) {
  if (!nrow(dd$variables)) return(tibble(estimate=NA_real_, ci_lo=NA_real_,
    ci_hi=NA_real_, ci_note="No observations"))
  formula <- reformulate(variable)
  estimate <- as.numeric(coef(svymean(formula, dd, na.rm=TRUE)))
  limits <- c(NA_real_, NA_real_)
  note <- "Design-based logit 95% CI"
  if (is.finite(estimate) && estimate>0 && estimate<1 && degf(dd)>0) {
    limits <- as.numeric(confint(svyciprop(formula, dd, method="logit",
      level=.95, df=degf(dd), na.rm=TRUE)))
  } else note <- "Boundary estimate or insufficient design df: logit CI unavailable"
  tibble(estimate=estimate, ci_lo=limits[1], ci_hi=limits[2], ci_note=note)
}
national <- coverage(des)
emit(pct_table(national), "manuscript_table3_national_coverage")
by_pred <- bind_rows(lapply(names(predictor_levels), function(v) {
  bind_rows(lapply(predictor_levels[[v]], function(lev) {
    keep <- !is.na(des$variables[[v]]) & des$variables[[v]]==lev
    bind_cols(tibble(characteristic=v, level=lev), coverage(des[keep, ]))
  }))
}))
emit(pct_table(by_pred), "annex2_table1_subgroup_coverage")
emit(pct_table(filter(by_pred, characteristic=="place_del")), "manuscript_table4_birth_location")
emit(pct_table(filter(by_pred, characteristic=="wealth_quintile")), "manuscript_table5_wealth_quintiles")
contrasts <- tibble(characteristic=names(predictor_levels),
  low=c("Non-facility","0","Q1 Poorest","None","Rural","1","<20"),
  high=c("Public","4+","Q5 Richest","Higher","Urban","6+","35+"))
endpoint_table <- bind_rows(lapply(seq_len(nrow(contrasts)), function(i) {
  v <- contrasts$characteristic[i]
  cd <- des[!is.na(des$variables[[v]]), ]
  low_flag <- as.character(cd$variables[[v]])==contrasts$low[i]
  high_flag <- as.character(cd$variables[[v]])==contrasts$high[i]
  lo <- hi <- NA_real_
  gap <- ratio_ci <- tibble(estimate=NA_real_, ci_lo=NA_real_,
    ci_hi=NA_real_, p_value=NA_real_)
  note <- "Endpoint category has no observations"
  if (any(low_flag) && any(high_flag)) {
    cd$variables$low_denominator <- as.numeric(low_flag)
    cd$variables$high_denominator <- as.numeric(high_flag)
    cd$variables$low_numerator <- cd$variables$chx_use*as.numeric(low_flag)
    cd$variables$high_numerator <- cd$variables$chx_use*as.numeric(high_flag)
    # Estimate all four moments jointly; do not treat the two domains as independent.
    joint <- svymean(~low_numerator+low_denominator+high_numerator+high_denominator, cd)
    m <- coef(joint)
    lo <- unname(m["low_numerator"]/m["low_denominator"])
    hi <- unname(m["high_numerator"]/m["high_denominator"])
    gap_stat <- svycontrast(joint, quote(high_numerator/high_denominator -
                                        low_numerator/low_denominator))
    gap <- scalar_ci(gap_stat, df=degf(cd), scale=100)
    note <- "Design-based 95% t CIs; joint delta method; ratio CI on log scale"
    if (lo>0 && hi>0) {
      log_ratio <- svycontrast(joint, quote(log(high_numerator/high_denominator) -
                                            log(low_numerator/low_denominator)))
      ratio_ci <- scalar_ci(log_ratio, df=degf(cd), exponentiate=TRUE)
    } else {
      if (lo>0) ratio_ci$estimate <- hi/lo
      note <- "Zero endpoint coverage: finite log-ratio CI unavailable; gap CI retained"
    }
    if (degf(cd)<=0) note <- "Insufficient design df: 95% CIs unavailable"
  }
  bind_cols(contrasts[i, ], tibble(low_coverage_pct=100*lo, high_coverage_pct=100*hi,
    ratio=ratio_ci$estimate, ratio_ci_lo=ratio_ci$ci_lo, ratio_ci_hi=ratio_ci$ci_hi,
    ratio_p_value=ratio_ci$p_value, difference_pp=gap$estimate,
    difference_ci_lo_pp=gap$ci_lo, difference_ci_hi_pp=gap$ci_hi,
    difference_p_value=gap$p_value, low_n_unweighted=sum(low_flag),
    high_n_unweighted=sum(high_flag), design_df=degf(cd), ci_note=note))
}))
emit(endpoint_table, "annex2_table2_endpoint_ratios_and_gaps")
emit(endpoint_table, "annex2_table2_endpoint_contrasts_summary")

# 5. Estimate six-month cohort coverage and national linear and omnibus trends.
cohorts <- sort(unique(na.omit(des$variables$birth_cohort)))
cohort_all <- bind_rows(lapply(cohorts, function(coh) {
  keep <- !is.na(des$variables$birth_cohort) & des$variables$birth_cohort==coh
  bind_cols(tibble(birth_cohort=coh), coverage(des[keep, ]))
})) %>% mutate(included_in_cohort_analysis=denominator_unweighted>=500)
# Small cohorts are documented in the sample accounting, not in coverage results.
emit(select(cohort_all, birth_cohort, denominator_unweighted, included_in_cohort_analysis),
     "manuscript_table2_cohort_inclusion_counts")
cohort_cov <- filter(cohort_all, included_in_cohort_analysis)
cohort_cov$reported_birth_cohort <- cohort_cov$birth_cohort
if (survey_label=="2024 DHS" && any(d$birth_year==2024, na.rm=TRUE) &&
    max(d$birth_month[d$birth_year==2024], na.rm=TRUE)==5) {
  cohort_cov$reported_birth_cohort[cohort_cov$birth_cohort=="2024 Jan-Jun"] <- "2024 Jan-May"
}
emit(pct_table(cohort_cov), "manuscript_table2_birth_cohort_coverage")
keep <- !is.na(des$variables$birth_cohort) & des$variables$birth_cohort %in% cohort_cov$birth_cohort
trend_des <- des[keep, ]
if (nrow(cohort_cov)<2) stop("At least two cohorts with 500 births are required for trend tests.")
trend_des$variables$cohort_num <- trend_des$variables$cohort_num -
  min(trend_des$variables$cohort_num)
ml <- svyglm(chx_use~cohort_num, design=trend_des, family=quasibinomial())
b <- unname(coef(ml)["cohort_num"]); se <- sqrt(vcov(ml)["cohort_num","cohort_num"])
mc <- svyglm(chx_use~factor(birth_cohort), design=trend_des, family=quasibinomial())
omnibus <- regTermTest(mc, ~factor(birth_cohort), method="Wald")
trend_result <- tibble(survey=survey_label, national_pct=100*national$estimate,
  national_ci_lo_pct=100*national$ci_lo, national_ci_hi_pct=100*national$ci_hi,
  OR_per_six_months=exp(b), OR_ci_lo=exp(b-qnorm(.975)*se), OR_ci_hi=exp(b+qnorm(.975)*se),
  linear_p=summary(ml)$coefficients["cohort_num","Pr(>|t|)"],
  omnibus_F=as.numeric(omnibus$Ftest), omnibus_num_df=as.numeric(omnibus$df),
  omnibus_den_df=as.numeric(omnibus$ddf), omnibus_p=as.numeric(omnibus$p))
emit(trend_result, "manuscript_table3_national_cohort_trends")

# 6. Equity analyses: Estimate wealth ridits, SII, RII, and Erreygers index with design-based CIs.
eq <- des[!is.na(des$variables$wealth_quintile), ]
w_totals <- as.numeric(svytable(~wealth_quintile, eq))
if (length(w_totals)!=5 || any(w_totals<=0)) stop("All five wealth quintiles need observations.")
shares <- w_totals/sum(w_totals)
ridits <- cumsum(shares)-shares/2
ridit_table <- tibble(wealth_quintile=wealth_levels,
  n_unweighted=vapply(wealth_levels, function(q)
    sum(as.character(eq$variables$wealth_quintile)==q), integer(1)),
  weighted_total_scaled_dhs_weights=w_totals, weighted_share=shares,
  weighted_share_pct=100*shares,
  cumulative_share_lower=c(0, head(cumsum(shares), -1)),
  cumulative_share_upper=cumsum(shares), ridit_rank=ridits)
# Ranks use the weighted known-CHX birth sample; weight totals are not population counts.
emit(ridit_table, "manuscript_table6_wealth_ridit_ranks")
eq$variables$ridit <- ridits[match(as.character(eq$variables$wealth_quintile), wealth_levels)]
eq$variables$chx_ridit_product <- eq$variables$chx_use*eq$variables$ridit
crit <- qt(.975, df=degf(eq))
reg_result <- function(model, measure, scale=1, exponentiate=FALSE) {
  b <- unname(coef(model)["ridit"]); se <- sqrt(vcov(model)["ridit","ridit"])
  transform <- if(exponentiate) exp else function(x) scale*x
  tibble(measure=measure, estimate=transform(b), ci_lo=transform(b-crit*se),
    ci_hi=transform(b+crit*se), p_value=2*pt(abs(b/se), df=degf(eq), lower.tail=FALSE))
}
sii <- svyglm(chx_use~ridit, design=eq, family=gaussian())
rii <- svyglm(chx_use~ridit, design=eq, family=quasipoisson(link="log"))
moments <- svymean(~chx_use+ridit+chx_ridit_product, eq)
eci <- svycontrast(moments, quote(8*(chx_ridit_product-chx_use*ridit)))
e <- as.numeric(coef(eci)); ese <- as.numeric(SE(eci))
equity <- bind_rows(reg_result(sii, "SII (percentage points)", scale=100),
  reg_result(rii, "RII (ratio)", exponentiate=TRUE),
  tibble(measure="Erreygers concentration index", estimate=e,
    ci_lo=e-crit*ese, ci_hi=e+crit*ese,
    p_value=2*pt(abs(e/ese), df=degf(eq), lower.tail=FALSE)))
emit(equity, "manuscript_table6_wealth_inequality")

# Combine the two endpoint contrasts and three rank-based measures for manuscript Tables 5 and 6.
wealth_endpoint <- filter(endpoint_table, characteristic=="wealth_quintile")
wealth_summary <- bind_rows(
  tibble(measure="Q5-Q1 absolute gap", estimate=wealth_endpoint$difference_pp,
    ci_lo=wealth_endpoint$difference_ci_lo_pp, ci_hi=wealth_endpoint$difference_ci_hi_pp,
    p_value=wealth_endpoint$difference_p_value, units="percentage points"),
  tibble(measure="Q5/Q1 relative ratio", estimate=wealth_endpoint$ratio,
    ci_lo=wealth_endpoint$ratio_ci_lo, ci_hi=wealth_endpoint$ratio_ci_hi,
    p_value=wealth_endpoint$ratio_p_value, units="ratio"),
  equity %>% mutate(units=c("percentage points", "prevalence ratio", "index")))
emit(wealth_summary, "manuscript_table5_table6_wealth_summary")

# 7. Estimate all state coverages and count states in coverage categories.
state_cov <- bind_rows(lapply(state_names, function(st) {
  keep <- !is.na(des$variables$state_name) & des$variables$state_name==st
  bind_cols(tibble(state=st, abbreviation=state_abbr[match(st,state_names)]), coverage(des[keep, ]))
})) %>% mutate(category=case_when(estimate<.10 ~ "<10%", estimate>.26 ~ ">26%",
  !is.na(estimate) ~ "10-26%", TRUE ~ "Not estimable"))
emit(pct_table(state_cov), "annex3_table1_state_coverage")
category_counts <- tibble(category=c(">26%","10-26%","<10%","Not estimable"),
  states=vapply(c(">26%","10-26%","<10%","Not estimable"),
    function(z) sum(state_cov$category==z), integer(1)))
emit(category_counts, "manuscript_table7_annex3_table2_state_categories")

# 8. Element for decomposition analysis: Estimate birth shares, CHX coverage, and national contributions with 95% CIs.
loc_des <- des[!is.na(des$variables$place_del), ]
components <- bind_rows(lapply(predictor_levels$place_del, function(pl) {
  keep <- as.character(loc_des$variables$place_del)==pl
  tmp <- loc_des
  tmp$variables$in_location <- as.numeric(keep)
  tmp$variables$location_chx <- tmp$variables$in_location*tmp$variables$chx_use
  birth_share <- proportion_ci(tmp, "in_location")
  p <- coverage(loc_des[keep, ])
  # P(location AND CHX) equals birth share times within-location coverage.
  # Its direct survey CI includes uncertainty in both components and their covariance.
  contribution_ci <- proportion_ci(tmp, "location_chx")
  tibble(survey=survey_label, location=pl, share=birth_share$estimate,
    coverage=p$estimate, contribution=contribution_ci$estimate,
    denominator_unweighted=p$denominator_unweighted,
    share_ci_lo=birth_share$ci_lo, share_ci_hi=birth_share$ci_hi,
    coverage_ci_lo=p$ci_lo, coverage_ci_hi=p$ci_hi,
    contribution_ci_lo=contribution_ci$ci_lo, contribution_ci_hi=contribution_ci$ci_hi,
    share_pct=100*share, share_ci_lo_pct=100*share_ci_lo, share_ci_hi_pct=100*share_ci_hi,
    coverage_pct=100*coverage, coverage_ci_lo_pct=100*coverage_ci_lo,
    coverage_ci_hi_pct=100*coverage_ci_hi,
    contribution_pp=100*contribution, contribution_ci_lo_pp=100*contribution_ci_lo,
    contribution_ci_hi_pp=100*contribution_ci_hi,
    share_ci_note=birth_share$ci_note, coverage_ci_note=p$ci_note,
    contribution_ci_note=contribution_ci$ci_note)
}))
emit(components, "manuscript_decomposition_birth_location_components")
emit(select(components, survey, location, share_pct, share_ci_lo_pct, share_ci_hi_pct,
  coverage_pct, coverage_ci_lo_pct, coverage_ci_hi_pct,
  contribution_pp, contribution_ci_lo_pp, contribution_ci_hi_pp,
  denominator_unweighted, share_ci_note, coverage_ci_note, contribution_ci_note),
  "manuscript_table4_birth_location_components_summary")

# 9. Plot logit-scale state funnels and tabulate 99.8% outliers (Annex 3).
p0 <- national$estimate
if (!is.finite(p0) || p0<=0 || p0>=1) stop("Funnel center needs national coverage between 0 and 1.")
z95 <- qnorm(.975); z998 <- qnorm(.999)
funnel <- state_cov %>% mutate(
  logit_se=ifelse(ci_lo>0 & ci_hi<1 & ci_hi>ci_lo,
    (qlogis(ci_hi)-qlogis(ci_lo))/(2*z95), NA_real_),
  precision=ifelse(is.finite(logit_se) & logit_se>0, 1/logit_se, NA_real_),
  lower95=plogis(qlogis(p0)-z95*logit_se),
  upper95=plogis(qlogis(p0)+z95*logit_se),
  lower998=plogis(qlogis(p0)-z998*logit_se),
  upper998=plogis(qlogis(p0)+z998*logit_se),
  status=case_when(!is.finite(precision) ~ "Not estimable",
    estimate>upper998 ~ "Positive", estimate<lower998 ~ "Negative", TRUE ~ "Within limits"))
funnel_table <- pct_table(funnel) %>% mutate(national_center_pct=100*p0,
  across(c(lower95,upper95,lower998,upper998), ~100*.x, .names="{.col}_pct")) %>%
  select(-lower95,-upper95,-lower998,-upper998)
emit(funnel_table, "annex3_funnel_state_analysis")
emit(tibble(survey=survey_label, positive=sum(funnel$status=="Positive"),
  negative=sum(funnel$status=="Negative"), within_limits=sum(funnel$status=="Within limits"),
  not_estimable=sum(funnel$status=="Not estimable"), national_center_pct=100*p0,
  two_sided_limit=.998, critical_z=z998), "annex3_table3_outlier_counts")
emit(tibble(survey=survey_label,
  positive_outliers=paste(funnel$state[funnel$status=="Positive"], collapse=", "),
  negative_outliers=paste(funnel$state[funnel$status=="Negative"], collapse=", ")),
  "annex3_table4_outlier_names")
plot_data <- filter(funnel, is.finite(precision))
if (!nrow(plot_data)) stop("No finite state logit standard errors available for funnel plot.")
precision_grid <- seq(min(plot_data$precision)*.7, max(plot_data$precision)*1.1, length.out=500)
curves <- bind_rows(lapply(c(.95,.998), function(level) {
  zz <- qnorm((1+level)/2)
  bind_rows(tibble(precision=precision_grid, bound="Lower", level=as.character(level),
                  coverage=plogis(qlogis(p0)-zz/precision_grid)),
            tibble(precision=precision_grid, bound="Upper", level=as.character(level),
                  coverage=plogis(qlogis(p0)+zz/precision_grid)))
}))
# Precision is 1/SE(logit), derived from unrounded survey confidence limits.
funnel_plot <- ggplot2::ggplot(plot_data, ggplot2::aes(precision, estimate)) +
  ggplot2::geom_line(data=curves,
    ggplot2::aes(precision, coverage, linetype=level, group=interaction(level,bound)),
    inherit.aes=FALSE, colour="grey40") +
  ggplot2::geom_hline(yintercept=p0, colour="#2166AC", linewidth=.7) +
  ggplot2::geom_point(ggplot2::aes(colour=status, shape=status), size=3) +
  ggplot2::geom_text(ggplot2::aes(label=abbreviation), vjust=-.8, size=3, check_overlap=FALSE) +
  ggplot2::scale_colour_manual(values=c(Negative="#238B45", Positive="#E08214", "Within limits"="grey35")) +
  ggplot2::scale_shape_manual(values=c(Negative=17, Positive=17, "Within limits"=16)) +
  ggplot2::scale_linetype_manual(values=c("0.95"="dashed", "0.998"="dotted"),
    labels=c("0.95"="95%", "0.998"="99.8%"), name="Limits") +
  ggplot2::scale_y_continuous(labels=scales::label_percent(accuracy=1), limits=c(0,1),
    expand=ggplot2::expansion(mult=c(.01,.04))) +
  ggplot2::labs(title=paste("State CHX coverage:", survey_label),
    subtitle=paste0("National reference ", round(100*p0,1), "%; triangles: two-sided 99.8% outliers"),
    x="Precision (1 / SE on logit scale)", y="Survey-weighted CHX coverage",
    colour="State status", shape="State status") + ggplot2::theme_minimal(base_size=12)
print(funnel_plot)
ggplot2::ggsave(file.path(outdir,paste0(prefix,"_annex3_funnel.png")), funnel_plot,
               width=11, height=8, dpi=300)

# A new PDF filename avoids overwriting a PDF that is open in a viewer.
funnel_pdf <- file.path(outdir, paste0(prefix, "_annex3_funnel_",
  format(Sys.time(), "%Y%m%d_%H%M%S"), ".pdf"))
ggplot2::ggsave(funnel_pdf, funnel_plot, width=11, height=8)
cat("Saved funnel PDF: ", funnel_pdf, "\n", sep="")
