# Safe source-refresh audit. New downloads are never automatically promoted.
audit_staged_data_updates <- function() {
  spec <- list(
    EPU = list(old="data/raw/epu_monthly.csv",
               fresh="data/incoming/epu_fred_new.csv", id="date", val="epu"),
    BOS = list(old="data/raw/bos_workbook_quarterly.csv",
               fresh="data/incoming/bos_valet_new.csv", id="quarter", val="BOS_INV"),
    WUI = list(old="data/raw/external_candidates/wuican_fred_table_2026-07-31_unreviewed.csv",
               fresh="data/incoming/wuican_fred_new.csv", id="quarter", val="value")
  )
  results <- lapply(names(spec), function(name) {
    s <- spec[[name]]
    if (!file.exists(s$fresh)) {
      return(data.frame(
        source = name, fresh_available=FALSE, overlap_count=NA_integer_,
        revised_rows=NA_integer_, new_rows=NA_integer_,
        first_new_period=NA_character_, last_new_period=NA_character_,
        action="No download staged; frozen snapshot used",
        stringsAsFactors=FALSE))
    }
    old <- read.csv(s$old, stringsAsFactors=FALSE, check.names=FALSE)
    now <- read.csv(s$fresh, stringsAsFactors=FALSE, check.names=FALSE)
    if (name=="BOS") names(old)[names(old)=="period"] <- "quarter"
    if (!all(c(s$id,s$val) %in% names(old)) ||
        !all(c(s$id,s$val) %in% names(now)))
      stop("Staged source schema changed for ",name)
    if (anyDuplicated(old[[s$id]]) || anyDuplicated(now[[s$id]]))
      stop("Duplicate source dates in staged audit for ",name)
    ids <- intersect(as.character(old[[s$id]]), as.character(now[[s$id]]))
    idx_old <- match(ids,old[[s$id]]); idx_new <- match(ids,now[[s$id]])
    x <- suppressWarnings(as.numeric(old[[s$val]][idx_old]))
    y <- suppressWarnings(as.numeric(now[[s$val]][idx_new]))
    changed <- (is.finite(x)&is.finite(y)&abs(x-y) > 1e-4) |
               xor(is.finite(x),is.finite(y))
    new_ids <- setdiff(as.character(now[[s$id]]),as.character(old[[s$id]]))
    data.frame(
      source=name, fresh_available=TRUE, overlap_count=length(ids),
      revised_rows=sum(changed), new_rows=length(new_ids),
      first_new_period=if(length(new_ids)) min(new_ids) else NA_character_,
      last_new_period=if(length(new_ids)) max(new_ids) else NA_character_,
      action="STAGED ONLY. Review release calendar, revisions and license before approval.",
      stringsAsFactors=FALSE)
  })
  out <- do.call(rbind,results)
  write_csv(out, "output/tables/staged_source_update_audit.csv")
  invisible(out)
}
