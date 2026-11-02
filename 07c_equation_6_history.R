# Equation 6 historical comparison. Run from the repository root:
# source("07c_equation_6_history.R")
# Keep 07_equation_6.R and its original data unchanged.
# This reads the supplied prepared data; it does not download or impute values.
# BOS expectations describe firms over two years, NOT household one-year views.
# BOS index follows BoC SDP2020-15 category weights: .005,.015,.025,.035
# applied to percentage shares. It is a bounded category index, not an exact mean.
# Archived import prices are linked to the current index at 2017Q1.
# Source definitions and limitations are in README_eq6_history.md.
suppressPackageStartupMessages({
 library(readr); library(dplyr); library(zoo); library(lmtest)
 library(sandwich); library(tseries)
})
out <- "results/eq6_history"
dir.create(out, recursive=TRUE, showWarnings=FALSE)
d <- read_csv("data/eq6_quarterly_extended.csv", show_col_types=FALSE)
d$quarter <- as.yearqtr(d$quarter, "%Y Q%q")
stopifnot(!anyNA(d$quarter), !anyDuplicated(d$quarter))
d <- arrange(d, quarter)
stopifnot(all(abs(diff(as.numeric(d$quarter))-.25)<1e-8))
for (v in c("oil_price","q_real","import_price","import_deflator")) {
 if(any(d[[v]]<=0,na.rm=TRUE)) stop("Non-positive price/index: ",v)
}
d <- d %>% mutate(pi_lag1=lag(pi), gap_lag1=lag(output_gap),
 dln_oil=log(oil_price)-lag(log(oil_price)),
 dln_q_lag1=lag(log(q_real)-lag(log(q_real))),
 dln_import=log(import_price)-lag(log(import_price)),
 dln_original=log(import_price_original)-lag(log(import_price_original)),
 dln_deflator=log(import_deflator)-lag(log(import_deflator)))
cq <- seq(as.yearqtr("2020 Q2"),as.yearqtr("2022 Q2"),by=.25)
cn <- paste0("d_",format(cq,"%Yq%q"))
for(j in seq_along(cq)) d[[cn[j]]] <- as.numeric(d$quarter==cq[j])
base <- c("pi_lag1","gap_lag1","dln_oil","dln_q_lag1","sc")
complete <- function(cols) d %>% filter(quarter>=as.yearqtr("1995 Q1"),
 quarter<=as.yearqtr("2026 Q2"),if_all(all_of(c("pi",cols)),is.finite))
original <- complete(c(base,"pi_e","dln_original"))
household <- complete(c(base,"pi_e","dln_import"))
long <- complete(c(base,"pi_e_bos","pi_e_bos_upper45","dln_import","dln_deflator"))
common <- household %>% filter(quarter %in% long$quarter)
fits <- list(); summaries <- list(); coefs <- list()
fit_one <- function(name,dat,exp,price,impulses=FALSE) {
 rhs <- c(base,exp,price,if(impulses) cn)
 m <- lm(reformulate(rhs,response="pi"),data=dat,na.action=na.fail)
 if(m$rank!=length(coef(m))) stop("Rank deficient model: ",name)
 h <- coeftest(m,vcov.=NeweyWest(m,lag=4,prewhite=FALSE,adjust=TRUE))
 fits[[name]] <<- m
 summaries[[name]] <<- tibble(model=name,n=nobs(m),first=format(min(dat$quarter),"%Y Q%q"),
 last=format(max(dat$quarter),"%Y Q%q"),residual_df=df.residual(m),adj_r2=summary(m)$adj.r.squared,
 bg1_p=bgtest(m,order=1)$p.value,bg4_p=bgtest(m,order=4)$p.value,bp_p=bptest(m)$p.value)
 coefs[[name]] <<- tibble(model=name,term=rownames(h),estimate=h[,1],hac_se=h[,2],hac_t=h[,3],hac_p=h[,4])
}
fit_one("original_37",original,"pi_e","dln_original")
fit_one("household_linked",household,"pi_e","dln_import")
fit_one("household_common",common,"pi_e","dln_import")
fit_one("BOS_common",common,"pi_e_bos","dln_import")
fit_one("BOS_long",long,"pi_e_bos","dln_import")
fit_one("BOS_long_covid9",long,"pi_e_bos","dln_import",TRUE)
fit_one("BOS_long_deflator",long,"pi_e_bos","dln_deflator")
fit_one("BOS_long_upper45",long,"pi_e_bos_upper45","dln_import")
summary_table <- bind_rows(summaries)
print(summary_table,width=Inf)
write_csv(summary_table,file.path(out,"model_comparison.csv"))
write_csv(bind_rows(coefs),file.path(out,"coefficients_HAC4.csv"))
saveRDS(fits,file.path(out,"models.rds"))
# Stationarity checks are preliminary, with low power and different nulls.
# ADF: unit-root null. KPSS: level-stationarity null. No automatic I(0)/I(1) labels.
st <- bind_rows(lapply(c("pi",base,"pi_e_bos","dln_import"),function(v) {
 x <- long[[v]]
 tibble(variable=v,adf_p=suppressWarnings(adf.test(x,k=3)$p.value),
        kpss_level_p=suppressWarnings(kpss.test(x,null="Level")$p.value))
}))
write_csv(st,file.path(out,"stationarity_checks.csv"))
long$quarter <- format(long$quarter,"%Y Q%q")
write_csv(long,file.path(out,"estimation_data_long.csv"))
# Plot residuals for the actual longer BOS model, not a different specification.
pdf(file.path(out,"residual_diagnostics.pdf"),width=9,height=7)
par(mfrow=c(2,2));plot(fits$BOS_long);dev.off()
capture.output(sessionInfo(),file=file.path(out,"session_info.txt"))
cat("\nSaved results to",out,"\n")
cat("Compare household_common with BOS_common for expectation-measure sensitivity.\n")
cat("Compare BOS_common with BOS_long for sample sensitivity.\n")
cat("Do not compare AIC across different estimation samples.\n")
cat("Longer history does not by itself establish stationarity or causal effects.\n")
# ADDITIONAL VALIDATION
# Fixed, limited comparisons. Do not select a specification by coefficient p-values.
# Every candidate below uses identical quarters. Changes alter interpretation.
if (!requireNamespace("urca", quietly=TRUE)) stop("Install urca for additional checks")
v <- d %>% mutate(delta_sc=sc-lag(sc),
                  delta_bos=pi_e_bos-lag(pi_e_bos))
for (j in 2:4) v[[paste0("pi_lag",j)]] <- dplyr::lag(v$pi,j)
all_needed <- c("pi",base,"pi_e_bos","dln_import","delta_sc","delta_bos",
                paste0("pi_lag",2:4))
v <- v %>% filter(quarter>=as.yearqtr("2001 Q2"),
                  quarter<=as.yearqtr("2026 Q2"),
                  if_all(all_of(all_needed),is.finite))
stopifnot(nrow(v)>40, all(abs(diff(as.numeric(v$quarter))-.25)<1e-8))
controls <- c("gap_lag1","dln_oil","dln_q_lag1","dln_import")
specs <- list(
 levels_AR1=c("pi_lag1",controls,"pi_e_bos","sc"),
 levels_AR2=c("pi_lag1","pi_lag2",controls,"pi_e_bos","sc"),
 levels_AR4=c(paste0("pi_lag",1:4),controls,"pi_e_bos","sc"),
 change_sc_AR2=c("pi_lag1","pi_lag2",controls,"pi_e_bos","delta_sc"),
 change_expectations_AR2=c("pi_lag1","pi_lag2",controls,"delta_bos","sc"),
 change_both_AR2=c("pi_lag1","pi_lag2",controls,"delta_bos","delta_sc"),
 levels_AR2_covid9=c("pi_lag1","pi_lag2",controls,"pi_e_bos","sc",cn))
mods <- lapply(specs,function(rhs) lm(reformulate(rhs,response="pi"),data=v,na.action=na.fail))
stopifnot(all(vapply(mods,function(m) m$rank==length(coef(m)),logical(1))))
checks <- bind_rows(lapply(names(mods),function(nm) {
 m <- mods[[nm]]; n <- nobs(m); k <- attr(logLik(m),"df")
 tibble(model=nm,n=n,first=format(min(v$quarter),"%Y Q%q"),
 last=format(max(v$quarter),"%Y Q%q"),residual_df=df.residual(m),
 AIC=AIC(m),AICc=AIC(m)+2*k*(k+1)/(n-k-1),BIC=BIC(m),
 bg1_p=bgtest(m,order=1)$p.value,bg4_p=bgtest(m,order=4)$p.value,
 bp_p=bptest(m)$p.value,
 inflation_lag_sum=sum(coef(m)[grepl("^pi_lag",names(coef(m)))]))
}))
hac <- bind_rows(lapply(names(mods),function(nm) {
 h <- coeftest(mods[[nm]],vcov.=NeweyWest(mods[[nm]],lag=4,prewhite=FALSE,adjust=TRUE))
 tibble(model=nm,term=rownames(h),estimate=h[,1],hac_se=h[,2],hac_t=h[,3],hac_p=h[,4])
}))
write_csv(checks,file.path(out,"lag_and_transformation_checks.csv"))
write_csv(hac,file.path(out,"lag_and_transformation_HAC.csv"))
saveRDS(mods,file.path(out,"lag_and_transformation_models.rds"))
# ADF with intercept or trend, maximum four lags selected by AIC.
# Print critical values rather than inventing p-values from urca statistics.
unit_report <- capture.output({
 for(nm in c("sc","pi_e_bos","delta_sc","delta_bos")) {
  cat("\nVARIABLE:",nm,"\n")
  for(typ in c("drift","trend")) {
   cat("\nADF deterministic specification:",typ,"\n")
   a <- urca::ur.df(v[[nm]],type=typ,lags=4,selectlags="AIC")
   cat("Test statistics (tau is the unit-root statistic):\n")
   print(a@teststat)
   cat("Critical values: reject for a tau statistic MORE NEGATIVE than its critical value.\n")
   print(a@cval)
   cat("ADF regression, including selected lag terms:\n")
   print(a@testreg)
  }
  cat("\nKPSS level and trend stationarity checks\n")
  for (kt in c("mu","tau")) {
   kp <- urca::ur.kpss(v[[nm]],type=kt,lags="short")
   cat("KPSS specification:",kt,"(mu=level, tau=trend)\n")
   cat("Statistic:",as.numeric(kp@teststat),"\n")
   cat("Critical values: reject stationarity when statistic EXCEEDS critical value.\n")
   print(kp@cval)
  }
 }
})
writeLines(unit_report,file.path(out,"stationarity_followup.txt"))
pdf(file.path(out,"historical_followup_plots.pdf"),width=10,height=7)
par(mfrow=c(2,2))
for(nm in c("sc","pi_e_bos","delta_sc","delta_bos"))
 plot(as.numeric(v$quarter),v[[nm]],type="l",main=nm,xlab="Year",ylab="Value")
for(nm in names(mods)) {
 m <- mods[[nm]];par(mfrow=c(2,2))
 plot(as.numeric(v$quarter),residuals(m),type="l",main=paste(nm,"residuals"),xlab="Year",ylab="Residual")
 abline(h=0,col="grey")
 acf(residuals(m),main=paste(nm,"residual ACF"))
 plot(fitted(m),residuals(m),main="Residuals vs fitted",xlab="Fitted",ylab="Residual")
 abline(h=0,col="grey")
 qqnorm(residuals(m));qqline(residuals(m))
}
dev.off()
cat("\nAdditional same-sample comparisons:\n"); print(checks,width=Inf)
cat("\nSend lag_and_transformation_checks.csv, lag_and_transformation_HAC.csv,\n")
cat("and stationarity_followup.txt from results/eq6_history for interpretation.\n")
cat("No specification has been automatically selected or used for forecasts.\n")

# Frozen working specification for the mock: no new estimation here.
# This model was already fitted in the comparisons above.
saveRDS(mods$levels_AR2, file.path(out,"selected_model.rds"))
write_csv(filter(checks,model=="levels_AR2"),file.path(out,"selected_model_diagnostics.csv"))
write_csv(filter(hac,model=="levels_AR2"),file.path(out,"selected_model_coefficients_HAC4.csv"))
