# ============================================================================
# 07b_equation_6_core.R: Equation 6 robustness, core inflation (oil test)
#
# PURPOSE
# The main Equation 6 model explains HEADLINE CPI, which includes gasoline and
# other energy. This script re-estimates the same model with two core measures
# as the dependent variable, to see how much of oil's effect on inflation is
# the direct pass-through of energy prices into the CPI basket:
#   (1) CPI excluding energy: removes gasoline, fuel oil, electricity, natural
#       gas every month. If oil's coefficient drops toward zero here, oil moves
#       headline inflation mainly through pump and heating prices.
#   (2) CPI-trim: the Bank of Canada's preferred core measure. Each month it
#       drops the 20% of the basket with the most extreme price changes
#       (top and bottom 20% by weight), whichever items they are.
# What stays the same as the main model: every regressor (lagged inflation of
# the SAME measure, headline 1-year expectations, lagged output gap, Brent
# growth, lagged REER growth, import-price growth, GSCPI), the nine COVID
# impulse dummies (2020 Q2 to 2022 Q2), the estimation sample, Newey-West
# standard errors (4 lags) and the forecast inputs. This is NOT the main model.
#
# DATA SOURCES
# CPI excluding energy: Statistics Canada Table 18-10-0004-01, Canada,
#   "All-items excluding energy", monthly index (2002=100), not seasonally
#   adjusted. Quarterly average, then year-over-year % change, the same
#   definition as headline pi in 07_equation_6.R.
#   https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=1810000401
# CPI-trim: Statistics Canada Table 18-10-0256-01 (Bank of Canada definitions),
#   Canada, "CPI-trim", monthly, year-over-year % change. Published only as a
#   y/y rate, so the quarterly value is the average of the three monthly y/y
#   rates (an approximation of the y/y change of the quarterly average).
#   https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=1810025601
# Everything else comes from 07_equation_6.R (see its header for sources).
#
# HOW TO RUN (from the repository root)
#   source("07_equation_6.R")       # builds dat, fi, models
#   source("07b_equation_6_core.R") # this script
# If 07_equation_6.R has not been run in this session, this script runs it.
# Outputs: results/eq6/core_*.csv and printed tables.
# ============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(zoo)
  library(lmtest); library(sandwich)
})
if (!all(c("dat", "fi", "rhs", "covid_dummies", "models") %in% ls()))
  source("07_equation_6.R")
for (pkg in c("cansim", "janitor"))
  if (!requireNamespace(pkg, quietly = TRUE)) stop("Install package: ", pkg)
dir.create("cansim_cache", showWarnings = FALSE)
options(cansim.cache_path = "cansim_cache")
out <- "results/eq6"

# ---- 1. Core inflation series, quarterly ------------------------------------
pick_one <- function(d, col, pattern, what) {
  labs <- unique(as.character(d[[col]]))
  hit <- labs[grepl(pattern, labs, ignore.case = TRUE)]
  if (length(hit) > 1 && any(grepl("year-over-year", hit, ignore.case = TRUE)))
    hit <- hit[grepl("year-over-year", hit, ignore.case = TRUE)]
  if (length(hit) != 1)
    stop(what, ": expected one series matching '", pattern, "', found: ",
         paste(hit, collapse = " | "))
  hit
}
to_q <- function(ref_date) as.yearqtr(as.Date(paste0(substr(ref_date, 1, 7), "-01")))

# (1) CPI excluding energy: index -> quarterly average -> y/y %
cpi4 <- janitor::clean_names(cansim::get_cansim("18-10-0004-01"))
lab_xe <- pick_one(cpi4, "products_and_product_groups", "^All-items excluding energy$",
                   "CPI excluding energy")
cpi_xe <- cpi4 %>%
  filter(as.character(geo) == "Canada", as.character(products_and_product_groups) == lab_xe) %>%
  mutate(quarter = to_q(ref_date)) %>%
  group_by(quarter) %>% summarise(idx = mean(value), n_m = n(), .groups = "drop") %>%
  filter(n_m == 3) %>% arrange(quarter) %>%
  mutate(pi_xenergy = 100 * (idx / dplyr::lag(idx, 4) - 1)) %>%
  select(quarter, pi_xenergy)

# (2) CPI-trim: monthly y/y % -> quarterly average
cpi256 <- janitor::clean_names(cansim::get_cansim("18-10-0256-01"))
mcol <- setdiff(names(cpi256)[sapply(cpi256, function(x) is.character(x) || is.factor(x))],
                c("ref_date", "geo", "dguid", "uom", "scalar_factor", "vector",
                  "coordinate", "status", "symbol", "terminated", "decimals",
                  "geo_uid", "hierarchy_for_geo", "uom_id", "scalar_id"))
mcol <- mcol[sapply(mcol, function(cn) any(grepl("trim", cpi256[[cn]], ignore.case = TRUE)))][1]
if (is.na(mcol)) stop("Could not find the CPI-trim column in 18-10-0256-01")
lab_trim <- pick_one(cpi256, mcol, "CPI-trim", "CPI-trim")
cpi_trim <- cpi256 %>%
  filter(as.character(geo) == "Canada", as.character(.data[[mcol]]) == lab_trim) %>%
  mutate(quarter = to_q(ref_date)) %>%
  group_by(quarter) %>% summarise(pi_trim = mean(value), n_m = n(), .groups = "drop") %>%
  filter(n_m == 3) %>% select(quarter, pi_trim)

core <- full_join(cpi_xe, cpi_trim, by = "quarter") %>% arrange(quarter) %>%
  mutate(pi_xenergy_lag1 = dplyr::lag(pi_xenergy), pi_trim_lag1 = dplyr::lag(pi_trim))
write_csv(core %>% mutate(quarter = format(quarter, "%Y Q%q")),
          file.path(out, "core_inflation_series.csv"))

# ---- 2. Same sample as the main model ----------------------------------------
d <- dat %>% left_join(core, by = "quarter")
for (v in c("pi_xenergy", "pi_xenergy_lag1", "pi_trim", "pi_trim_lag1"))
  if (anyNA(d[[v]])) stop("Missing ", v, " in the Equation 6 sample: ",
                          paste(format(d$quarter[is.na(d[[v]])]), collapse = ", "))
x_other <- setdiff(rhs, "pi_lag1")   # every regressor except lagged inflation

fit <- function(y, ylag) {
  d2 <- d; d2$y <- d2[[y]]; d2$y_lag1 <- d2[[ylag]]
  lm(reformulate(c("y_lag1", x_other, covid_dummies), response = "y"), data = d2)
}
core_models <- list(
  headline   = fit("pi", "pi_lag1"),               # identical to the main model
  ex_energy  = fit("pi_xenergy", "pi_xenergy_lag1"),
  cpi_trim   = fit("pi_trim", "pi_trim_lag1"))
for (n in names(core_models)) if (anyNA(coef(core_models[[n]]))) stop("Rank-deficient: ", n)

nw <- function(m) coeftest(m, vcov. = NeweyWest(m, lag = 4, prewhite = FALSE, adjust = TRUE))
row_for <- function(m, name, term) {
  ct <- nw(m)
  tibble(model = name, term = term, estimate = ct[term, 1], nw_se = ct[term, 2], p = ct[term, 4])
}
terms_show <- c("y_lag1", "pi_e", "gap_lag1", "dln_oil", "dln_q_lag1", "dln_import", "sc")
coef_tab <- bind_rows(lapply(names(core_models), function(n)
  bind_rows(lapply(terms_show, function(t) row_for(core_models[[n]], n, t)))))
diag_tab <- bind_rows(lapply(names(core_models), function(n) {
  m <- core_models[[n]]
  tibble(model = n, n = nobs(m), adj_r2 = summary(m)$adj.r.squared, AIC = AIC(m),
         bg1_p = bgtest(m, order = 1)$p.value, bg4_p = bgtest(m, order = 4)$p.value,
         bp_p = bptest(m)$p.value)
}))
write_csv(coef_tab, file.path(out, "core_coefficients_HAC.csv"))
write_csv(diag_tab, file.path(out, "core_diagnostics.csv"))

cat("\n===== Equation 6 robustness: headline vs core inflation (same sample,",
    "same regressors, nine COVID dummies) =====\n")
cat("Sample:", format(min(d$quarter)), "to", format(max(d$quarter)), "n =", nrow(d), "\n")
cat("\n-- Fit and diagnostics (p-values; below 0.05 = problem) --\n")
print(diag_tab %>% mutate(across(where(is.numeric), ~ round(.x, 3))), width = Inf)
cat("\n-- Key coefficients, Newey-West (4 lags). y_lag1 = lagged inflation of the same measure --\n")
print(coef_tab %>% mutate(cell = sprintf("%.3f (p=%.3f)", estimate, p)) %>%
        select(term, model, cell) %>% pivot_wider(names_from = model, values_from = cell),
      width = Inf)
oil <- coef_tab %>% filter(term == "dln_oil")
cat("\n-- The oil test: effect of a 10% rise in Brent on inflation, same quarter (pp) --\n")
print(oil %>% transmute(model, effect_of_10pct_oil = round(0.1 * estimate, 3), p = round(p, 3)))
cat("Share of the headline oil effect that remains in core:",
    sprintf("ex-energy %.0f%%, CPI-trim %.0f%%",
            100 * oil$estimate[oil$model == "ex_energy"] / oil$estimate[oil$model == "headline"],
            100 * oil$estimate[oil$model == "cpi_trim"] / oil$estimate[oil$model == "headline"]), "\n")
for (n in c("ex_energy", "cpi_trim")) {
  cat("\n==================== Core model:", n, "(Newey-West, 4 lags) ====================\n")
  print(nw(core_models[[n]]))
}

# ---- 3. Forecasts with the same scenario inputs ------------------------------
# Q3 uses the published core value when all three months are out; it then
# becomes lagged inflation for Q4, as in the headline script.
zero_d <- as_tibble(setNames(as.list(rep(0, length(covid_dummies))), covid_dummies))
spec <- list(headline = c("pi", NA), ex_energy = c("pi_xenergy", "pi_xenergy"),
             cpi_trim = c("pi_trim", "pi_trim"))
fc <- list()
for (n in names(core_models)) {
  ycol <- spec[[n]][1]
  act_tab <- if (n == "headline") {
    if (exists("actual_pi")) rename(actual_pi, a = pi_actual) else tibble(quarter = as.yearqtr(character()), a = numeric())
  } else core %>% transmute(quarter, a = .data[[ycol]]) %>% filter(is.finite(a))
  for (case in unique(fi$scenario)) {
    path <- fi %>% filter(scenario == case) %>% arrange(quarter)
    prev <- tail(d[[ycol]], 1)
    for (j in seq_len(nrow(path))) {
      new <- bind_cols(path[j, ], zero_d); new$y_lag1 <- prev
      pred <- as.numeric(predict(core_models[[n]], newdata = new))
      a <- act_tab$a[act_tab$quarter == path$quarter[j]]
      val <- if (length(a) == 1) a else pred
      fc[[length(fc) + 1]] <- tibble(model = n, scenario = case, quarter = path$quarter[j],
                                     model_value = pred, value = val,
                                     source = if (length(a) == 1) "actual" else "forecast")
      prev <- val
    }
  }
}
fc <- bind_rows(fc)
write_csv(fc %>% mutate(quarter = format(quarter, "%Y Q%q")), file.path(out, "core_forecasts.csv"))
cat("\n===== Inflation path by measure, y/y % (Q3 actual where published) =====\n")
print(fc %>% transmute(model, scenario,
                       quarter = paste0(format(quarter, "%Y Q%q"), ifelse(source == "actual", " (actual)", "")),
                       value = round(value, 2)) %>%
        pivot_wider(names_from = quarter, values_from = value), width = Inf)
cat("\nLatest published core values:\n")
print(core %>% filter(quarter >= as.yearqtr("2025 Q3")) %>%
        transmute(quarter = format(quarter, "%Y Q%q"), ex_energy = round(pi_xenergy, 2),
                  cpi_trim = round(pi_trim, 2)))
message("Core-inflation robustness outputs saved to ", out, "/core_*.csv")
