# ============================================================================
# 07_equation_6.R — Inflation / Phillips curve
# Matches the team's R libraries and the professor's nine-step workflow.
# Run from the repository root: source("07_equation_6.R")
#
source("PresentationPlotScripts/consistent_plot_style.R")
#
# Install once:
# install.packages(c("dplyr","tidyr","readr","ggplot2","zoo",
#                    "tseries","lmtest","sandwich","urca"))
#
# DATA CONTRACT (real observations, not illustrative values):
# data/eq6_quarterly.csv must contain one row per quarter and these columns:
# quarter,pi,pi_e,output_gap,oil_price,q_real,import_price,sc
# quarter: YYYY QN; other columns numeric; unavailable values blank.
# pi: year-over-year change in quarterly-average CPI, percent (team convention).
# Default outcome: year-over-year change in quarterly-average headline CPI (%). pi_lag1 uses SAME measure.
# Automatic partial collection is available if data/eq6_supporting.csv exists:
# quarter,sc if the raw CSCE file is present; otherwise also pi_e. It downloads
# the Equation 4 import deflator, CPI, Brent, team REER and the
# SAME MPR output-gap series as Equation 5 (INDINF_OUTGAPMPR_Q).
# Preferred files: CCUI/data/raw/CES_DEMOGRAPHICS.csv,
# data/raw/1210016901-eng.csv, data/raw/gscpi_data.xls. With these present,
# no eq6_supporting.csv is needed. Install readxl as well.
# Install cansim,janitor,quantmod,jsonlite for this path. Otherwise use the
# complete quarterly file above. Supporting inputs must be actual source data.
# pi_e: CSCE 1-year-ahead expected inflation, percent, NOT perceived inflation.
# output_gap: percent of potential output; agreed BoC historical series/vintage.
# oil_price: quarterly average MONTHLY Brent spot price, USD/barrel.
# q_real: quarterly REER index, rising = CAD appreciation. Reuse team series.
# import_price: quarterly merchandise import-price index; keep one index type.
# sc: GSCPI index level (can be negative), NOT the shorter CSBC obstacle share.
# Optional columns: pi_headline,pi_trim,pi_median for outcome robustness.
# Do not fill pre-survey pi_e with 2%, interpolation, or current inflation.
#
# SOURCE REGISTER: data/eq6_sources.csv (one row per variable):
# variable,source,url,units,frequency,aggregation,vintage,notes
# Enter the actual downloaded source selections and extraction date.
# CPI: StatCan 18-10-0004-01, Canada, All-items excluding gasoline.
# https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=1810000401
# Expectations: BoC CSCE, Chart 1, 1-year-ahead; starts 2014Q4.
# https://www.bankofcanada.ca/publications/canadian-survey-of-consumer-expectations/canadian-survey-of-consumer-expectations-survey-data/
# Output gap: BoC MPR estimate, INDINF_OUTGAPMPR_Q, same as Equation 5.
# https://www.bankofcanada.ca/valet/observations/INDINF_OUTGAPMPR_Q/json
# Equation 5's HP gap is only a comparison; do not substitute it here.
# Brent: EIA monthly Europe Brent spot price.
# https://www.eia.gov/dnav/pet/PET_PRI_SPT_S1_M.htm
# REER: team uses FRED CCRETT01CAQ661N; CEER is a different choice.
# https://fred.stlouisfed.org/series/CCRETT01CAQ661N
# Robustness import prices: same implicit goods import deflator as Equation 4:
# 100 * current-price Imports of goods / chained-2017 Imports of goods,
# StatCan 36-10-0104-01, seasonally adjusted at annual rates.
# https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3610010401
# Baseline uses uploaded 12-10-0169-01, BOP, SA, Paasche, total merchandise.
# The equation-4 deflator is a separately labelled same-sample robustness model.
# Supply chain: NY Fed GSCPI, monthly average to quarter.
# https://www.newyorkfed.org/research/policy/gscpi
#
# FINAL COURSE SPECIFICATION (not the earlier illustrative version):
# pi_t = b0 + b1*pi_(t-1) + b2*pi_e_t + b3*gap_(t-1)
#        + b4*Delta ln oil_t + b5*Delta ln q_(t-1)
#        + b6*Delta ln import_price_t + b7*sc_t + error_t
# No separate T^CAN in this final equation. Tariff extensions would be separate.
# No coefficient is forced to have its theoretical sign.
# ============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(ggplot2)
  library(zoo); library(tseries); library(lmtest); library(sandwich)
  library(urca)
})
start_q <- as.yearqtr("1995 Q1", "%Y Q%q")
end_q <- as.yearqtr("2026 Q2", "%Y Q%q")

# COVID impulse dummies, 2020 Q2 to 2022 Q2 (one per quarter), the same set as
# Equations 1A to 5. The main model ("covid") uses all nine, so Equation 6
# treats the pandemic exactly like the other equations.
covid_q <- seq(as.yearqtr("2020 Q2"), as.yearqtr("2022 Q2"), by = 0.25)
covid_dummies <- paste0("d_", format(covid_q, "%Yq%q"))
covid_dummy_exprs <- setNames(
  lapply(covid_q, function(q) rlang::expr(as.numeric(quarter == !!q))), covid_dummies)
dir.create("data", showWarnings = FALSE)
out <- "results/eq6"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
dir.create("plots", showWarnings = FALSE)
save_csv <- function(x, name) {
  if ("quarter" %in% names(x)) x$quarter <- format(x$quarter, "%Y Q%q")
  write_csv(x, file.path(out, name), na = "")
}

# STEP 1: COLLECT / VALIDATE INPUTS
# Helpers for adapters from downloaded monthly sources. All three months
# must be present and finite. No na.rm=TRUE partial-quarter estimates.
monthly_mean <- function(x) {
  stopifnot(all(c("date", "value") %in% names(x)))
  x <- x %>% mutate(month = as.yearmon(as.Date(date)))
  if (anyDuplicated(x$month)) stop("Duplicate month in monthly input")
  x %>% mutate(quarter = as.yearqtr(month)) %>% group_by(quarter) %>%
    summarise(n_months = n(), value = if (n() == 3 && all(is.finite(value)))
      mean(value) else NA_real_, .groups = "drop")
}
cpi_to_quarterly_yoy <- function(x) {
  # x: date, value (monthly CPI INDEX). Fill calendar BEFORE lagging.
  x <- x %>% mutate(month = as.yearmon(as.Date(date))) %>% arrange(month)
  if (anyDuplicated(x$month)) stop("Duplicate CPI month")
  x <- tibble(month = seq(min(x$month), max(x$month), by = 1/12)) %>%
    left_join(select(x, month, value), by = "month") %>%
    mutate(date = as.Date(month))
  q <- monthly_mean(select(x, date, value)) %>% arrange(quarter)
  q %>% mutate(value = 100 * (value / dplyr::lag(value, 4) - 1))
}
input <- "data/eq6_quarterly.csv"
import_file <- "data/raw/1210016901-eng.csv"
gscpi_file <- "data/raw/gscpi_data.xlsx"
csce_paths <- c("CCUI/data/raw/CES_DEMOGRAPHICS.csv","data/raw/CES_DEMOGRAPHICS.csv")
csce_file <- csce_paths[file.exists(csce_paths)][1]
expectations <- NULL
if(!is.na(csce_file)) {
  lines <- read_lines(csce_file)
  header <- which(grepl('^"date",',lines) & grepl("CES_C1_SHORT_TERM",lines))[1]
  if(is.na(header)) stop("CSCE observation header not found")
  obs <- read_csv(csce_file,skip=header-1,show_col_types=FALSE)
  expectations <- obs %>% transmute(
    quarter=as.yearqtr(date,"%YQ%q"),
    pi_e=as.numeric(CES_C1_SHORT_TERM))
  if(anyNA(expectations$quarter)||anyDuplicated(expectations$quarter))
    stop("Invalid CSCE dates")
  save_csv(expectations,"verified_CSCE_expectations.csv")
}
required <- c("quarter","pi","pi_e","output_gap","oil_price",
              "q_real","import_price","sc")
# Collection adapter matching Equation 3. It does not invent survey history,
# output-gap estimates or supply data. Complete file takes precedence on reruns.
if (!file.exists(input) &&
    (file.exists("data/eq6_supporting.csv") ||
     (!is.null(expectations) && file.exists(import_file) && file.exists(gscpi_file)))) {
  for(pkg in c("cansim","janitor","quantmod","jsonlite"))
    if(!requireNamespace(pkg,quietly=TRUE)) stop("Install collection package: ",pkg)
  dir.create("cansim_cache",showWarnings=FALSE)
  options(cansim.cache_path="cansim_cache")
  cpi_raw <- janitor::clean_names(cansim::get_cansim("18-10-0004-01"))
  label <- "All-items"
  labels <- unique(as.character(cpi_raw$products_and_product_groups))
  if(!label %in% labels) {
    print(labels[grepl("gasoline",labels,ignore.case=TRUE)])
    stop("Verify the CPI label in the collection adapter")
  }
  cm <- cpi_raw %>% filter(as.character(geo)=="Canada",
                as.character(products_and_product_groups)==label) %>%
    transmute(date=as.Date(paste0(substr(ref_date,1,7),"-01")),value=value)
  cpi_q <- cpi_to_quarterly_yoy(cm) %>% select(quarter,pi=value)
  oil <- quantmod::getSymbols("MCOILBRENTEU",src="FRED",auto.assign=FALSE)
  oil_q <- monthly_mean(tibble(date=zoo::index(oil),value=as.numeric(oil[,1]))) %>%
    select(quarter,oil_price=value)
  reer <- quantmod::getSymbols("CCRETT01CAQ661N",src="FRED",auto.assign=FALSE)
  reer_q <- tibble(quarter=as.yearqtr(zoo::index(reer)),q_real=as.numeric(reer[,1]))
  if(anyDuplicated(reer_q$quarter)) stop("Duplicate REER quarter")
  gap_url <- "https://www.bankofcanada.ca/valet/observations/INDINF_OUTGAPMPR_Q/json"
  gj <- jsonlite::fromJSON(gap_url,flatten=TRUE)
  if(!all(c("d","INDINF_OUTGAPMPR_Q.v") %in% names(gj$observations)))
    stop("Unexpected output-gap API schema; inspect Valet response")
  gap_q <- as_tibble(gj$observations) %>%
    transmute(quarter=as.yearqtr(as.Date(d)),
              output_gap=as.numeric(INDINF_OUTGAPMPR_Q.v))
  if(anyDuplicated(gap_q$quarter)) stop("Duplicate output-gap quarter")
  # Reproduce Equation 4's deflator without sourcing its regressions/forecasts.
  gr <- janitor::clean_names(cansim::get_cansim("36-10-0104-01"))
  ip <- gr %>% filter(as.character(geo)=="Canada",
             as.character(estimates)=="Imports of goods",
             as.character(seasonal_adjustment)=="Seasonally adjusted at annual rates",
             as.character(prices) %in% c("Current prices","Chained (2017) dollars")) %>%
    transmute(quarter=as.yearqtr(as.yearmon(ref_date,"%Y-%m")),
              prices=as.character(prices),value=value)
  if(!nrow(ip)||anyDuplicated(ip[,c("quarter","prices")]))
    stop("Import deflator selection missing or duplicated; inspect table labels")
  import_q <- ip %>% pivot_wider(names_from=prices,values_from=value) %>%
    transmute(quarter,import_deflator=100*`Current prices`/`Chained (2017) dollars`)
  # Intended baseline: uploaded displayed StatCan table, 2017Q1 onward.
  if(file.exists(import_file)) {
    il <- read_lines(import_file)
    hi <- which(grepl('^"Trade","Basis",',il))[1]
    if(is.na(hi)) stop("Displayed import CSV header not found")
    # One units row plus exactly eight series in this verified download.
    iw <- read_csv(import_file,skip=hi-1,n_max=9,
                   col_types=cols(.default=col_character()),show_col_types=FALSE)
    dims <- c("Trade","Basis","Seasonal adjustment","Index","Weighting")
    iw <- iw %>% filter(Weighting %in% c("Paasche current weighted","Laspeyres fixed weighted")) %>%
      fill(all_of(dims),.direction="down")
    row <- iw %>% filter(Trade=="Import",Basis=="Balance of payments",
             `Seasonal adjustment`=="Seasonally adjusted",Index=="Price index",
             Weighting=="Paasche current weighted")
    if(nrow(row)!=1) stop("Import-price baseline selection must return one series")
    baseline <- row %>% pivot_longer(matches("^Q[1-4] [0-9]{4}$"),
                       names_to="period",values_to="import_price") %>%
      transmute(quarter=as.yearqtr(period,"Q%q %Y"),
                import_price=as.numeric(import_price))
    if(anyNA(baseline)||anyDuplicated(baseline$quarter)) stop("Invalid import-price observations")
    import_q <- full_join(baseline,import_q,by="quarter")
  } else {
    stop("Missing baseline trade-price index: ",import_file,
         ". Do not silently substitute the implicit deflator.")
  }
  if(file.exists(gscpi_file)) {
    if(!requireNamespace("readxl",quietly=TRUE)) stop("Install readxl to read GSCPI")
    gm <- readxl::read_excel(gscpi_file,sheet="GSCPI Monthly Data",col_types="text")
    if(!all(c("Date","GSCPI") %in% names(gm))) stop("GSCPI column names changed")
    gm <- gm %>% transmute(date=as.Date(Date,"%d-%b-%Y"),
                           value=suppressWarnings(as.numeric(GSCPI))) %>%
      filter(!is.na(date))
    supporting <- monthly_mean(gm) %>% select(quarter,sc=value)
    support_cols <- c("quarter","sc")
    if(is.null(expectations)) stop("Raw CSCE file missing: put it in CCUI/data/raw/")
  } else {
    supporting <- read_csv("data/eq6_supporting.csv",show_col_types=FALSE)
    support_cols <- c("quarter","sc")
    if(is.null(expectations)) support_cols <- c(support_cols,"pi_e")
    if(!all(support_cols %in% names(supporting))) stop("Supporting columns missing")
    supporting$quarter <- as.yearqtr(supporting$quarter,"%Y Q%q")
  }
  if(anyNA(supporting$quarter)||anyDuplicated(supporting$quarter)) stop("Invalid supporting quarters")
  combined <- tibble(quarter=seq(start_q-1.25,end_q,by=.25)) %>%
    left_join(cpi_q,by="quarter") %>% left_join(oil_q,by="quarter") %>%
    left_join(reer_q,by="quarter") %>%
    left_join(gap_q,by="quarter") %>%
    left_join(import_q,by="quarter") %>%
    left_join(select(supporting,all_of(support_cols)),by="quarter") %>%
    mutate(quarter=format(quarter,"%Y Q%q"))
  if(!is.null(expectations)) {
    combined$quarter <- as.yearqtr(combined$quarter,"%Y Q%q")
    combined <- combined %>% left_join(expectations,by="quarter") %>%
      mutate(quarter=format(quarter,"%Y Q%q"))
  }
  write_csv(combined,input,na="")
  message("Quarterly file assembled. Record actual sources in the source register.")
}
if (!file.exists(input)) {
  template <- as.data.frame(matrix(NA_real_, nrow = 1, ncol = length(required)))
  names(template) <- required
  template$quarter <- "1995 Q1"
  write_csv(template, "data/eq6_quarterly_TEMPLATE.csv", na = "")
  write_csv(tibble(variable = required[-1], source = "", url = "", units = "",
                   frequency = "", aggregation = "", vintage = "", notes = ""),
            "data/eq6_sources_TEMPLATE.csv")
  stop("Missing ", input, ". Templates created. Populate with real data; no estimates run.")
}
raw <- read_csv(input, show_col_types = FALSE, na = c("", "NA", ".."))
if (!all(required %in% names(raw)))
  stop("Missing input columns: ", paste(setdiff(required, names(raw)), collapse = ", "))
raw$quarter <- as.yearqtr(raw$quarter, "%Y Q%q")
if (anyNA(raw$quarter) || anyDuplicated(raw$quarter))
  stop("Quarter must be unique and formatted YYYY QN")
numeric_cols <- setdiff(names(raw), "quarter")
for (v in numeric_cols) {
  original <- raw[[v]]
  raw[[v]] <- suppressWarnings(as.numeric(original))
  if (any(!is.na(original) & is.na(raw[[v]]))) stop("Non-numeric values in ", v)
  if (any(is.infinite(raw[[v]]))) stop("Infinite values in ", v)
}
for (v in c("oil_price", "q_real", "import_price"))
  if (any(raw[[v]] <= 0, na.rm = TRUE)) stop(v, " must be positive for logarithms")
if (!file.exists("data/eq6_sources.csv"))
  warning("Source register missing. Record selections, aggregation and vintage before submission.")
# Regular calendar prevents a lag from jumping across a missing quarter.
raw <- tibble(quarter = seq(min(raw$quarter), max(max(raw$quarter), end_q), by = .25)) %>%
  left_join(raw, by = "quarter") %>% filter(quarter <= end_q)
coverage <- bind_rows(lapply(required[-1], function(v) {
  ok <- which(is.finite(raw[[v]]))
  tibble(variable = v, n = length(ok),
         first = if(length(ok)) format(raw$quarter[min(ok)], "%Y Q%q") else NA_character_,
         last = if(length(ok)) format(raw$quarter[max(ok)], "%Y Q%q") else NA_character_)
}))
print(coverage); save_csv(coverage, "coverage.csv")

# STEP 2: PLOT VARIABLES
p <- raw %>% select(all_of(required)) %>% pivot_longer(-quarter) %>%
  ggplot(aes(as.Date(quarter), value)) + geom_line(na.rm = TRUE) +
  facet_wrap(~name, scales = "free_y", ncol = 2) + theme_minimal() +
  labs(x = NULL, y = NULL, title = "Equation 6 inputs (units differ by panel)")
ggsave("plots/eq6_2A_inputs.png", p, width = 10, height = 10, dpi = 300)

# STEP 3: STATIONARITY
# Use longest consecutive observed run, not na.omit across calendar holes.
longest_run <- function(x) {
  runs <- rle(is.finite(x)); ends <- cumsum(runs$lengths)
  candidates <- which(runs$values)
  if (!length(candidates)) return(numeric())
  k <- candidates[which.max(runs$lengths[candidates])]
  x[seq.int(ends[k] - runs$lengths[k] + 1, ends[k])]
}
test_series <- function(x, v) {
  z <- longest_run(x)
  if (length(z) < 16 || sd(z) == 0)
    return(tibble(variable=v,n=length(z),adf_p=NA_real_,kpss_p=NA_real_))
  tibble(variable=v,n=length(z),
         adf_p=suppressWarnings(adf.test(z, k= min(4L, floor((length(z)-1)^(1/3))))$p.value),
         kpss_p=suppressWarnings(kpss.test(z, null="Level", lshort=TRUE)$p.value))
}
# tseries ADF includes constant/trend, matching the team's convention.
# Also save ur.df drift and trend versions with BIC lag selection for review.
sink(file.path(out, "adf_deterministic_terms.txt"))
for(v in required[-1]) {
  z <- longest_run(raw[[v]])
  if(length(z)>=20 && sd(z)>0) {
    cat("\n",v,"\n")
    print(summary(ur.df(z,type="drift",lags=4,selectlags="BIC")))
    print(summary(ur.df(z,type="trend",lags=4,selectlags="BIC")))
  }
}
sink()
stationarity_levels <- bind_rows(lapply(required[-1], function(v) test_series(raw[[v]],v)))
save_csv(stationarity_levels,"stationarity_levels.csv")
# ADF H0: unit root. KPSS H0: level stationarity. Non-rejection is not proof.
# Tests have low power in short samples and may be affected by breaks.

# STEPS 4–5: TRANSFORM / CONSTRUCT LAGS BEFORE DROPPING MISSING ROWS
eq6 <- raw %>% arrange(quarter) %>% mutate(
  pi_lag1=dplyr::lag(pi), pi_lag2=dplyr::lag(pi,2), gap_lag1=dplyr::lag(output_gap),
  dln_oil=log(oil_price)-dplyr::lag(log(oil_price)),
  dln_q=log(q_real)-dplyr::lag(log(q_real)),
  dln_q_lag1=dplyr::lag(dln_q),
  dln_import=log(import_price)-dplyr::lag(log(import_price)),
  dln_import_deflator=if("import_deflator" %in% names(raw))
    log(import_deflator)-dplyr::lag(log(import_deflator)) else NA_real_,
  !!!covid_dummy_exprs) %>%
  filter(quarter>=start_q,quarter<=end_q)
# Unscaled log differences match Equation 3 and the slides. A 1% price change
# corresponds to about .01 times its coefficient in inflation percentage points.
rhs <- c("pi_lag1","pi_e","gap_lag1","dln_oil","dln_q_lag1","dln_import","sc")
save_csv(eq6,"prepared_quarterly.csv")
save_csv(bind_rows(lapply(c("pi",rhs),function(v)test_series(eq6[[v]],v))),
         "stationarity_model_variables.csv")
usable <- complete.cases(eq6[,c("pi",rhs)])
save_csv(eq6 %>% mutate(usable=usable) %>% select(quarter,usable),"sample_audit.csv")
dat <- eq6[usable,]
if(nrow(dat)<25) stop("Fewer than 25 complete observations; resolve coverage before estimation")
if(any(abs(diff(as.numeric(dat$quarter))-.25)>1e-8))
  stop("Internal holes in estimation sample. Resolve missing quarters before serial-correlation tests.")
cat("Full-model sample:",format(min(dat$quarter)),"to",format(max(dat$quarter)),
    "n =",nrow(dat),"\n")

# STEP 6: OLS — COURSE MODEL FIRST, NO AUTOMATIC MODEL SWITCH
f <- reformulate(rhs, response="pi")
m_base <- lm(f,data=dat,na.action=na.fail)
# Main model: course equation + the nine COVID impulse dummies (2020 Q2 to 2022 Q2)
m_covid <- lm(reformulate(c(rhs, covid_dummies), response="pi"),
              data=dat,na.action=na.fail)
models <- list(course=m_base,covid=m_covid)
# Two-lag alternatives: add inflation two quarters back (pi_lag2). Motivation:
# the main model fails Breusch-Godfrey at 1 lag (p = 0.035 in the Oct 20 run),
# and a second lag of the dependent variable is the standard way to absorb
# leftover serial correlation. Compare diagnostics before adopting either.
#   lag2       = course equation + pi_lag2 (no COVID dummies)
#   lag2_covid = main model (nine COVID dummies) + pi_lag2
models$lag2 <- lm(reformulate(c(rhs, "pi_lag2"), response="pi"), data=dat, na.action=na.fail)
models$lag2_covid <- lm(reformulate(c(rhs, "pi_lag2", covid_dummies), response="pi"),
                        data=dat, na.action=na.fail)
if("import_deflator" %in% names(raw) &&
   all(is.finite(dat$dln_import_deflator))) {
  # Same sample isolates the price-measure change from sample-length effects.
  models$deflator_same_sample <- lm(update(f,.~.-dln_import+dln_import_deflator),
                                  data=dat,na.action=na.fail)
}
for(name in names(models)) {
  if(anyNA(coef(models[[name]]))) stop("Rank-deficient model: ",name)
}

# STEP 7: DIAGNOSTICS — BG order 1 and 4; BP; VIF; HAC INFERENCE
diagnose <- function(m,name) {
  vc <- NeweyWest(m,lag=4,prewhite=FALSE,adjust=TRUE)
  ct <- coeftest(m,vcov.=vc)
  save_csv(tibble(model=name,term=rownames(ct),estimate=ct[,1],
                  hac_se=ct[,2],statistic=ct[,3],p_value=ct[,4]),paste0(name,"_coefficients_HAC.csv"))
  ci <- coefci(m,vcov.=vc)
  save_csv(tibble(term=rownames(ci),lower=ci[,1],upper=ci[,2]),paste0(name,"_CI_HAC.csv"))
  X <- model.matrix(m)[,-1,drop=FALSE]
  vif <- sapply(seq_len(ncol(X)),function(j) {
    if(ncol(X)==1) return(1)
    aux <- lm(X[,j]~X[,-j,drop=FALSE])
    1/(1-summary(aux)$r.squared)
  })
  save_csv(tibble(term=colnames(X),vif=vif),paste0(name,"_VIF.csv"))
  tibble(model=name,n=nobs(m),adj_r2=summary(m)$adj.r.squared,AIC=AIC(m),
         bg1_p=bgtest(m,order=1)$p.value,bg4_p=bgtest(m,order=4)$p.value,
         bp_p=bptest(m)$p.value)
}
diag_table <- bind_rows(lapply(names(models),function(n)diagnose(models[[n]],n)))
save_csv(diag_table,"diagnostics.csv")
cat("\n===== Equation 6: fit and diagnostics (p-values; below 0.05 = problem) =====\n")
print(diag_table %>% mutate(across(where(is.numeric), ~ round(.x, 3))), width = Inf)
for (name in names(models)) {
  cat("\n==================== Equation 6, model:", name,
      "(Newey-West, 4 lags) ====================\n")
  print(coeftest(models[[name]],
                 vcov. = NeweyWest(models[[name]], lag = 4, prewhite = FALSE, adjust = TRUE)))
}
save_csv(as.data.frame(cor(dat[,rhs])) %>% tibble::rownames_to_column("variable"),"correlations.csv")
# HAC changes uncertainty estimates; it does not fix endogeneity or dynamic bias.
# A passing diagnostic does not prove exogeneity or select the final model.
res <- tibble(quarter=dat$quarter,residual=residuals(m_base),fitted=fitted(m_base),actual=dat$pi)
save_csv(res,"course_fitted_residuals.csv")
ggsave("plots/eq6_7A_residuals.png",ggplot(res,aes(as.Date(quarter),residual))+
         geom_line()+geom_hline(yintercept=0,lty=2)+theme_minimal()+
         labs(x=NULL,y="Inflation residual (pp)"),width=8,height=5,dpi=300)
png("plots/eq6_7B_residual_ACF.png",width=1200,height=700,res=150)
acf(residuals(m_base),main="Equation 6 baseline residual ACF");dev.off()
# COVID window interaction test, only if both regimes have enough observations.
# GFC test is not estimable with CSCE beginning in 2014Q4.
dat$covid_window <- as.numeric(dat$quarter>=as.yearqtr("2020 Q1") &
                                dat$quarter<=as.yearqtr("2021 Q4"))
break_fit <- lm(as.formula(paste("pi ~ (",paste(rhs,collapse=" + "),") * covid_window")),data=dat)
if(!anyNA(coef(break_fit)) && df.residual(break_fit)>10) {
  capture.output(anova(m_base,break_fit),file=file.path(out,"covid_break_F_test.txt"))
  cat("\n===== COVID-window break test (2020 Q1 to 2021 Q4) =====\n")
  print(anova(m_base,break_fit))
} else writeLines("COVID interaction test not estimable with adequate rank/df.",
                  file.path(out,"covid_break_F_test.txt"))
# Classical nested F test assumes appropriate error structure; exploratory only.

# STEP 8: INTERPRETATION / SAVE MODELS AND REPORT
capture.output(summary(m_base),summary(m_covid),file=file.path(out,"OLS_summaries.txt"))
saveRDS(list(models=models,data=dat,definition="year-over-year change of quarterly-average CPI"),
        file.path(out,"eq6_models.rds"))
writeLines(c(
  paste("Full equation sample:",format(min(dat$quarter)),"to",format(max(dat$quarter)),"n =",nrow(dat)),
  "Main model adds nine COVID impulse dummies (2020 Q2 to 2022 Q2), as in Equations 1A to 5; the course equation without dummies is the benchmark.",
  "CSCE expectations shorten the sample. Earlier missing expectations were not imputed.",
  "Supply measure is GSCPI. A CSBC obstacle-share alternative requires a separately labelled short-sample model.",
  "Import prices and REER may overlap. Check VIF and economic interpretation.",
  "Year-over-year inflation overlaps across quarters. Review BG tests and HAC inference.",
  "Output gap is an estimate; document its definition and vintage.",
  "Revised data and contemporaneous regressors do not support automatic causal interpretation.",
  "Report stationarity/break results; do not change the equation mechanically on a p-value.",
  "Full-model GFC break test is unavailable because expectations start after the GFC."
),file.path(out,"empirical_analysis_notes.txt"))

# STEP 9: CONDITIONAL FORECAST — ONLY WITH EXPLICIT SCENARIO INPUTS
# Optional data/eq6_forecast_inputs.csv:
# quarter,scenario,pi_e,gap_lag1,dln_oil,dln_q_lag1,dln_import,sc
# Future regressor changes in unscaled Delta ln units, gap/expectations in %.
# Each scenario must start immediately after the last estimation quarter and
# have a complete uninterrupted quarterly path. No fabricated forecasts.
fp <- "data/eq6_forecast_inputs.csv"

# ---- Build the forecast inputs if the file does not exist --------------------
# 2026 Q3 to 2027 Q2. The file is rebuilt automatically if it does not reach
# 2027 Q2, or if forecasts/eq5.csv is newer (Equation 5 was rerun).
# Delete data/eq6_forecast_inputs.csv to rebuild after new releases (CSCE Q3
# survey, BoC Q2 output gap in the Oct 28 MPR, new Brent/REER months).
build_eq6_forecast_inputs <- function(dat, raw) {
  q1 <- as.yearqtr("2026 Q1"); q2 <- as.yearqtr("2026 Q2"); q3 <- as.yearqtr("2026 Q3")
  if (tail(dat$quarter, 1) != q2)
    stop("Inputs below assume estimation ends in 2026 Q2; it ends in ", format(tail(dat$quarter, 1)))
  fred_q <- function(code) {
    x <- quantmod::getSymbols(code, src = "FRED", auto.assign = FALSE)
    tibble(month = as.yearmon(zoo::index(x)), value = as.numeric(x[, 1])) %>%
      filter(is.finite(value)) %>% mutate(quarter = as.yearqtr(month)) %>%
      group_by(quarter) %>% summarise(n = n(), value = mean(value), .groups = "drop")
  }
  pick <- function(tbl, q, name) {
    r <- tbl %>% filter(quarter == q)
    if (!nrow(r)) stop(name, ": no data for ", format(q))
    cat(sprintf("  %-30s %s: %.3f (%d months)\n", name, format(q), r$value, r$n)); r$value
  }
  cat("\n===== Equation 6 forecast inputs =====\n")
  # Expected inflation: CSCE 1-year-ahead; Q3 survey if present, else held at Q2.
  pe <- raw %>% filter(is.finite(pi_e)) %>% arrange(quarter)
  pi_e_q3 <- if (q3 %in% pe$quarter) pe$pi_e[pe$quarter == q3] else tail(pe$pi_e, 1)
  cat(sprintf("  %-30s Q3 and Q4: %.2f%%\n", "CSCE 1-yr expectations", pi_e_q3))
  # Output gap, lagged: BoC Q2 if published, else Equation 5 nowcast; Q3 from
  # Equation 5 (06_equation_5.R, Oct 20, 2026 run), the same in every scenario.
  # Q4 gaps by scenario (enter 2027 Q1 lagged): forecasts/eq5.csv if present,
  # otherwise the Oct 20 Equation 5 run.
  gap_q2 <- if (any(raw$quarter == q2 & is.finite(raw$output_gap)))
    raw$output_gap[raw$quarter == q2] else -0.55
  gap_q3 <- -0.39
  gap_q4 <- c(lower = -0.03, same = -0.35, higher = -1.09)
  gap_q1_27 <- gap_q4   # fallback if Equation 5 has not produced 2027 Q1
  f5 <- file.path("forecasts", "eq5.csv")
  if (file.exists(f5)) {
    g5 <- read_csv(f5, show_col_types = FALSE)
    gap_q3 <- g5$gap[g5$quarter == "2026 Q3" & g5$scenario == "same"]
    gap_q4 <- setNames(g5$gap[g5$quarter == "2026 Q4"], g5$scenario[g5$quarter == "2026 Q4"])
    if (any(g5$quarter == "2027 Q1"))
      gap_q1_27 <- setNames(g5$gap[g5$quarter == "2027 Q1"], g5$scenario[g5$quarter == "2027 Q1"])
    cat("  Output gaps read from forecasts/eq5.csv\n")
  }
  cat(sprintf("  %-30s Q2: %.2f, Q3: %.2f, Q4: %.2f / %.2f / %.2f\n", "Output gap (Equation 5)",
              gap_q2, gap_q3, gap_q4[["lower"]], gap_q4[["same"]], gap_q4[["higher"]]))
  # Brent: FRED monthly for Q2/Q3; Q4 = US$105 and 2027 Q1 = US$94.90,
  # EIA Short-Term Energy Outlook (Oct 6, 2026), Table 2
  # https://www.eia.gov/outlooks/steo/
  brent <- fred_q("MCOILBRENTEU")
  b2 <- pick(brent, q2, "Brent (FRED MCOILBRENTEU)"); b3 <- pick(brent, q3, "Brent (FRED MCOILBRENTEU)")
  b4 <- 105
  b5 <- 94.90
  b6 <- 87.00   # 2027 Q2, same EIA STEO table
  # REER (enters lagged): monthly FRED, same family as Equations 1 and 4.
  reer <- fred_q("CCRETT01CAM661N")
  r1 <- pick(reer, q1, "REER (FRED CCRETT01CAM661N)"); r2 <- pick(reer, q2, "REER (FRED CCRETT01CAM661N)")
  r3 <- pick(reer, q3, "REER (FRED CCRETT01CAM661N)")
  # Supply chain: GSCPI Jul-Sep 2026 from the workbook; Q4 held at Q3.
  gm <- readxl::read_excel(gscpi_file, sheet = "GSCPI Monthly Data", col_types = "text") %>%
    transmute(date = as.Date(Date, "%d-%b-%Y"), value = suppressWarnings(as.numeric(GSCPI))) %>%
    filter(!is.na(date), is.finite(value))
  sc3 <- gm %>% filter(as.yearqtr(date) == q3) %>% pull(value)
  if (!length(sc3)) stop("GSCPI has no 2026 Q3 months; download the latest file")
  sc3 <- mean(sc3)
  cat(sprintf("  %-30s Q3 and Q4: %.3f\n", "GSCPI", sc3))
  # Import prices = sample-average trend + US import share x change in T^CAN.
  # T^CAN (00_tariff_can.R, as Equations 3-4): Q2 0.820, Q3 0.207; Q4 scenarios.
  # US share of real imports, 2026 Q2 (Equation 4): 94,456 / (94,456 + 66,698).
  # Caveat: the trade price index excludes duties, so this treats the input as
  # a duty-inclusive import price.
  trend <- mean(dat$dln_import); us_share <- 94456 / (94456 + 66698)
  t4 <- c(lower = 0, same = 0.830, higher = 1.872)
  cat(sprintf("  %-30s trend %.4f per quarter, US share %.3f\n", "Import prices", trend, us_share))
  # 2027 Q1: expectations and GSCPI held at Q3; REER held at Q3, so the
  # lagged REER change is 0; T^CAN stays at its Q4 level, so import prices
  # grow at trend; lagged gap = the scenario's Q4 gap.
  # 2027 Q2: same holds; lagged gap = the scenario's 2027 Q1 gap.
  bind_rows(lapply(names(t4), function(sc) tibble(
    quarter = c("2026 Q3", "2026 Q4", "2027 Q1", "2027 Q2"), scenario = sc,
    pi_e = rep(pi_e_q3, 4), gap_lag1 = c(gap_q2, gap_q3, gap_q4[[sc]], gap_q1_27[[sc]]),
    dln_oil = c(log(b3 / b2), log(b4 / b3), log(b5 / b4), log(b6 / b5)),
    dln_q_lag1 = c(log(r2 / r1), log(r3 / r2), 0, 0),
    dln_import = c(trend + us_share * (0.207 - 0.820) / 100,
                   trend + us_share * (t4[[sc]] - 0.207) / 100,
                   trend, trend),
    sc = rep(sc3, 4))))
}
rebuild <- !file.exists(fp) ||
  !any(grepl("2027 Q2", readLines(fp, warn = FALSE))) ||
  (file.exists("forecasts/eq5.csv") && file.mtime("forecasts/eq5.csv") > file.mtime(fp))
if (rebuild) {
  write_csv(build_eq6_forecast_inputs(dat, raw), fp)
  message("Built ", fp)
}

fi <- read_csv(fp, show_col_types = FALSE)
needed <- c("quarter","scenario",setdiff(rhs,"pi_lag1"))
if(!all(needed %in% names(fi))) stop("Forecast columns missing")
fi$quarter <- as.yearqtr(fi$quarter,"%Y Q%q")
if(anyNA(fi$quarter)||anyNA(fi$scenario)) stop("Invalid forecast quarter/scenario")
zero_dummies <- setNames(as.list(rep(0, length(covid_dummies))), covid_dummies)

# ---- Actual inflation for forecast quarters already published ----------------
# Headline CPI (StatCan 18-10-0004-01, Canada, All-items), y/y change of the
# quarterly average, the same definition as pi. A quarter counts as actual only
# when all three months are published. Actual values replace the forecast for
# that quarter and become the lagged inflation for the next quarter.
actual_pi <- tryCatch({
  if (!requireNamespace("cansim", quietly = TRUE)) stop("cansim not installed")
  dir.create("cansim_cache", showWarnings = FALSE)
  options(cansim.cache_path = "cansim_cache")
  cpi_all <- janitor::clean_names(cansim::get_cansim("18-10-0004-01"))
  cm_all <- cpi_all %>%
    filter(as.character(geo) == "Canada",
           as.character(products_and_product_groups) == "All-items") %>%
    transmute(date = as.Date(paste0(substr(ref_date, 1, 7), "-01")), value = value)
  cpi_to_quarterly_yoy(cm_all) %>% filter(is.finite(value)) %>%
    transmute(quarter, pi_actual = value)
}, error = function(e) {
  message("Could not load actual CPI (", conditionMessage(e), "); using model forecasts only")
  tibble(quarter = as.yearqtr(character()), pi_actual = numeric())
})

results <- list()
# Which model's path is saved to forecasts/eq6.csv (read by Equations 2, 3, 7).
# Options: "covid" (main model), "course", "lag2", "lag2_covid". Change only
# after comparing the diagnostics printed above.
main_model <- "covid"
for (mname in c("covid","course","lag2","lag2_covid")) {
  for(case in unique(fi$scenario)) {
    path <- fi %>% filter(scenario==case) %>% arrange(quarter)
    if(anyDuplicated(path$quarter) ||
       abs(as.numeric(path$quarter[1])-as.numeric(tail(dat$quarter,1))-.25)>1e-8 ||
       any(abs(diff(as.numeric(path$quarter))-.25)>1e-8)) stop("Forecast path must be contiguous")
    previous <- tail(dat$pi,1); previous2 <- tail(dat$pi,2)[1]
    path$pi_model <- NA_real_; path$pi_forecast <- NA_real_; path$source <- "forecast"
    for(j in seq_len(nrow(path))) {
      new <- bind_cols(path[j,], as_tibble(zero_dummies)); new$pi_lag1 <- previous; new$pi_lag2 <- previous2
      path$pi_model[j] <- as.numeric(predict(models[[mname]],newdata=new))
      act <- actual_pi$pi_actual[actual_pi$quarter == path$quarter[j]]
      if (length(act) == 1) {          # published: use the actual value
        path$pi_forecast[j] <- act; path$source[j] <- "actual"
      } else {
        path$pi_forecast[j] <- path$pi_model[j]
      }
      previous2 <- previous
      previous <- path$pi_forecast[j]  # next quarter's lag = actual if known
    }
    results[[paste(mname, case)]] <- path %>% mutate(model = mname)
  }
}
fc <- bind_rows(results)
save_csv(fc,"conditional_forecasts.csv")
# Save this household-expectations model's path as a comparison
# (forecasts/eq6_household.csv). The team's selected Equation 6 path, which
# Equations 2, 3 and 7 read, is forecasts/eq6.csv from 07e_equation_6_selected_path.R.
dir.create("forecasts", showWarnings = FALSE)
write_csv(fc %>% filter(model == main_model) %>%
            transmute(scenario, quarter = format(quarter, "%Y Q%q"), pi = pi_forecast, source),
          file.path("forecasts", "eq6_household.csv"))
cat("Saved forecasts/eq6_household.csv (model:", main_model, ")\n")
cat("\n===== Equation 6 forecast: headline CPI inflation, y/y % =====\n")
cat("Main model = 'covid' (nine COVID dummies, as Equations 1A to 5); 'course' = benchmark\n")
cat("2026 Q2 actual:", round(tail(dat$pi, 1), 2), "\n")
known <- fc %>% filter(source == "actual") %>% distinct(quarter, pi_forecast, .keep_all = TRUE)
if (nrow(known)) {
  for (k in seq_len(nrow(known))) {
    mod_q <- fc %>% filter(quarter == known$quarter[k], model == "covid") %>% pull(pi_model)
    cat(format(known$quarter[k], "%Y Q%q"), "actual:", round(known$pi_forecast[k], 2),
        "(published; main model would have predicted", round(mod_q[1], 2),
        ") -> used as lagged inflation for the next quarter\n")
  }
}
print(fc %>% transmute(model, scenario,
                       quarter = paste0(format(quarter, "%Y Q%q"),
                                        ifelse(source == "actual", " (actual)", "")),
                       pi_forecast = round(pi_forecast, 2)) %>%
        tidyr::pivot_wider(names_from = quarter, values_from = pi_forecast), width = Inf)
# Forecasts are y/y inflation of quarterly-average CPI, not q/q CPI changes.
# No multi-step interval is claimed; regressor and parameter uncertainty remain.
message("Equation 6 outputs saved to ",out," and plots/eq6_*.png")
