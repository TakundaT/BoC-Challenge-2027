# One-click ONLINE update and full CIUI analysis.
# source("run_all.R") from CIUI; or source("CIUI/run_all.R") from repo root.
# Download failures produce a warning and still run the verified offline EPU model.
local({
  initial <- getwd()
  on.exit(setwd(initial), add = TRUE)
  if (!file.exists("scripts/00_helpers.R") &&
      file.exists("CIUI/scripts/00_helpers.R")) setwd("CIUI")
  if (!file.exists("scripts/00_helpers.R")) stop("Cannot locate CIUI scripts.")
  source("scripts/00_helpers.R", local = TRUE)
  source("scripts/07_wui.R", local = TRUE)
  source("scripts/01_collect_sources.R", local = TRUE)
  cat("\n== Fetching online research series (safe, staged) ==\n")
  tryCatch(refresh_wuican(), error = function(e) {
    warning("WUI refresh unavailable; keeping previous reviewed/staged data: ",
            conditionMessage(e), call. = FALSE)
  })
  tryCatch(refresh_epu_fred(), error = function(e) {
    warning("EPU refresh unavailable; keeping reviewed workbook snapshot: ",
            conditionMessage(e), call. = FALSE)
  })
  tryCatch(refresh_bos_valet(), error = function(e) {
    warning("BOS refresh unavailable; keeping reviewed workbook survey extract: ",
            conditionMessage(e), call. = FALSE)
  })
  cat("\n== Running reviewed offline EPU + available WUI research pipeline ==\n")
  source("run_pipeline.R", local = TRUE)
})
