# One-quarter baseline projection using the frozen selected-model coefficients.
# Run from repository root: source("07d_equation_6_selected_forecast.R")
# Base R only. No downloads, re-estimation, or changes to earlier model outputs.
# Inputs are conditional assumptions documented in README_eq6_history.md.
run_selected_baseline <- function() {
 c <- read.csv("results/eq6_history/selected_model_coefficients_HAC4.csv",check.names=FALSE)
 dg <- read.csv("results/eq6_history/selected_model_diagnostics.csv")
 fi <- read.csv("data/eq6_selected_forecast_inputs.csv",check.names=FALSE)
 terms <- c("(Intercept)","pi_lag1","pi_lag2","gap_lag1","dln_oil","dln_q_lag1","dln_import","pi_e_bos","sc")
 if(nrow(dg)!=1L || dg$n!=100 || dg$model!="levels_AR2" ||
    dg$first!="2001 Q3" || dg$last!="2026 Q2") stop("Unexpected selected-model sample.")
 if(nrow(c)!=length(terms) || anyDuplicated(c$term) ||
    !setequal(c$term,terms) || !all(c$model=="levels_AR2") ||
    !all(is.finite(c$estimate))) stop("Invalid selected coefficients.")
 if(nrow(fi)!=1L || fi$quarter!="2026 Q4" || fi$scenario!="baseline_conditional")
   stop("This script implements the documented single Q4 baseline only.")
 required <- setdiff(terms,"(Intercept)")
 if(!all(required %in% names(fi)) ||
    !all(vapply(fi[required],function(x) is.numeric(x)&&all(is.finite(x)),logical(1))))
   stop("Missing/nonfinite forecast inputs.")
 if(!all(c("input_status","input_notes") %in% names(fi)) ||
    anyNA(fi$input_notes) || !nzchar(fi$input_notes)) stop("Document assumptions.")
 h <- read.csv("data/eq6_quarterly_extended.csv")
 q2 <- h[h$quarter=="2026 Q2",];q1 <- h[h$quarter=="2026 Q1",]
 if(nrow(q2)!=1L || nrow(q1)!=1L || abs(fi$pi_lag2-q2$pi)>1e-8)
   stop("Q2 inflation lag does not match history.")
 # Q3 inflation is the supplied actual in the team's earlier saved output.
 # Reverify that observation before presenting it as independently checked.
 x <- c("(Intercept)"=1,unlist(fi[required],use.names=TRUE))
 accounting <- data.frame(term=c$term,coefficient=c$estimate,
                          input=unname(x[c$term]))
 accounting$contribution_pp <- accounting$coefficient*accounting$input
 prediction <- sum(accounting$contribution_pp)
 if(!is.finite(prediction)) stop("Nonfinite projection.")
 fc <- data.frame(quarter=fi$quarter,scenario=fi$scenario,model="levels_AR2",
                  n_estimation=100,sample="2001 Q3--2026 Q2",pi_forecast=prediction,
                  source="conditional_projection",conditioning_Q3_pi=fi$pi_lag1,
                  change_from_Q3_pp=prediction-fi$pi_lag1)
 out <- "results/eq6_selected"
 dir.create(out,recursive=TRUE,showWarnings=FALSE)
 write.csv(fc,file.path(out,"conditional_forecasts.csv"),row.names=FALSE)
 write.csv(accounting,file.path(out,"baseline_accounting.csv"),row.names=FALSE)
 print(fc,row.names=FALSE)
 cat("Conditional baseline only. These are not three tariff scenarios.\n")
 cat("No core inflation model or Equation 7 has been updated.\n")
 invisible(fc)
}
run_selected_baseline()
