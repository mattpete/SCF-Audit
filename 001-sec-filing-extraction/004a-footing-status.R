## ============================================================================
## 004a  FOOTING STATUS, ONE ROW PER FILING               step 004, check and requeue
## Reads everything filed so far and says, per filing, whether its cash flow
## statement adds up - and if not, which of the two different problems it has.
## In : 003b-footing-checks/   the per-column footing check 000-frame-builder writes
## Out: 004-extract-status/footing_status.csv   one row per filing, every batch
##      004-extract-status/scan_queue.csv       the ones needing a human or a re-read
## ============================================================================
## WHY A SEPARATE SCRIPT. The footing check runs per batch, so its escalate /
## review lists only ever describe the batch just filed. This rebuilds the
## whole picture from the accumulated store, so progress can be read at any
## time without re-running anything, and a filing fixed in a later batch stops
## appearing in the queue.
##
## THE TWO PROBLEMS ARE NOT THE SAME AND MUST NOT SHARE A QUEUE.
##   arithmetic  the sections do not sum to the printed net change, or the cash
##               balance does not roll forward. The reader got a number or a
##               column wrong, so re-transcribing on a stronger model is worth
##               paying for.
##   no_subtotal a section subtotal was never found. Usually the located text
##               is cut short at a page break (K-Tron FY2001 lost its financing
##               section that way), and no reader can recover text that is not
##               there, so this wants a human looking at the filing - NOT a
##               paid re-read.
## Measured on the 91 Walmart statements the detection was built against: 203
## of 203 period-columns foot and neither queue has an entry, so anything
## landing in either one is worth taking seriously rather than shrugging at.
## ============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(arrow); library(readr)
})

SD <- Sys.getenv("SEC_DATA_PATH"); stopifnot(nzchar(SD))
FD <- paste0(SD, "/003b-footing-checks")
OD <- paste0(SD, "/004-extract-status")
if (!dir.exists(FD)) stop("nothing filed yet: no ", FD)
dir.create(OD, recursive = TRUE, showWarnings = FALSE)

F <- open_dataset(FD) |> collect()
OK <- c("foots", "foots (no roll-forward printed)")

## ---- one row per filing ----------------------------------------------------
## A filing is only "ok" when EVERY period-column it prints adds up. A 10-K
## shows three years side by side and a wrong cell sits in just one of them, so
## taking the best column would hide exactly the error being looked for.
st <- F |>
  mutate(col_ok = verdict %in% OK,
         col_arith = !verdict %in% c(OK, "not testable"),
         col_nosub = verdict == "not testable") |>
  group_by(accession, cik, coname, form, fdate, rdate, year) |>
  summarise(n_cols      = n(),
            n_ok        = sum(col_ok),
            n_arith     = sum(col_arith),
            n_nosub     = sum(col_nosub),
            worst_diff  = suppressWarnings(max(abs(diff_net), na.rm = TRUE)),
            .groups = "drop") |>
  mutate(worst_diff = ifelse(is.finite(worst_diff), worst_diff, NA_real_),
         ## arithmetic outranks a missing subtotal: if any column of the filing
         ## contradicts itself the whole filing is worth re-reading, whatever
         ## the other columns did
         status = case_when(n_arith > 0 ~ "rescan_arithmetic",
                            n_nosub > 0 ~ "check_no_subtotal",
                            TRUE        ~ "ok"),
         pct_ok = round(100 * n_ok / n_cols, 1))

## ---- carry the wrong-entity flag alongside the arithmetic ------------------
## A statement belonging to another company passes every arithmetic check, so
## the two findings have to be read together: "adds up" is not "is the right
## company". 004b writes the flag; it is joined here rather than recomputed so
## there is one definition of it. Absent file => no flag, not a clean bill.
EF <- paste0(OD, "/entity_flags.csv")
if (file.exists(EF)) {
  ef <- read_csv(EF, show_col_types = FALSE,
                 col_types = cols(.default = col_character(),
                                  entity_mismatch = col_logical())) |>
    select(accession, entity_named, entity_mismatch) |> distinct(accession, .keep_all = TRUE)
  st <- st |> left_join(ef, by = "accession") |>
    mutate(entity_mismatch = coalesce(entity_mismatch, FALSE))
} else {
  st$entity_named <- NA_character_
  st$entity_mismatch <- NA   # unknown, not FALSE - 004b has not been run
}

## ---- is this filing even in the sample? ------------------------------------
## 001b's screen decides whether the FILER is a main reporting entity. Carried
## here so one table answers both questions, which are independent: a
## subsidiary's statement can foot perfectly and still not belong in the
## sample, and 128 of the first 953 transcribed filings are exactly that.
## TWO COLUMNS, NOT ONE. `main_entity` says the filer has listed shares, which
## is the filter for anything needing a share price. `sample_group` says which
## sample it belongs to, and "debt-only utility" is a sample in its own right,
## not an exclusion - see 001b's header. Reporting only main_entity would hide
## the debt-only filers as though they were mistakes.
ES <- paste0(SD, "/001b-entity-screen/entity_screen.parquet")
if (file.exists(ES)) {
  es <- arrow::read_parquet(ES)
  keepc <- intersect(c("cik10", "main_entity", "debt_only", "sample_group",
                       "in_extract_scope"), names(es))
  st <- st |>
    mutate(cik10 = sprintf("%010d", suppressWarnings(as.integer(cik)))) |>
    left_join(es |> select(all_of(keepc)), by = "cik10") |>
    mutate(across(any_of(c("main_entity", "debt_only", "in_extract_scope")),
                  ~ coalesce(.x, FALSE))) |>
    select(-cik10)
  if (!"sample_group" %in% names(st))
    st$sample_group <- ifelse(st$main_entity, "listed equity", "excluded")
  st$sample_group <- coalesce(st$sample_group, "excluded")
} else {
  st$main_entity <- NA
  st$debt_only <- NA
  st$sample_group <- NA_character_
  st$in_extract_scope <- NA
}

write_csv(st, paste0(OD, "/footing_status.csv"))

q <- st |> filter(status != "ok") |> arrange(status, cik, fdate)
write_csv(q, paste0(OD, "/scan_queue.csv"))

## ---- report ----------------------------------------------------------------
cat("\n=== filings filed so far:", nrow(st), " period-columns:", sum(st$n_cols), "===\n\n")
print(table(st$status))
cat(sprintf("\ncolumns that add up: %d of %d (%.1f%%)\n",
            sum(st$n_ok), sum(st$n_cols), 100 * sum(st$n_ok) / sum(st$n_cols)))
cat(sprintf("filings clean       : %d of %d (%.1f%%)\n",
            sum(st$status == "ok"), nrow(st),
            100 * sum(st$status == "ok") / nrow(st)))

cat("\n--- by filing year ---\n")
print(as.data.frame(st |> group_by(year) |>
  summarise(filings = n(), clean = sum(status == "ok"),
            pct = round(100 * clean / filings, 1), .groups = "drop")),
  row.names = FALSE)

if (isTRUE(any(st$entity_mismatch))) {
  em <- st |> filter(entity_mismatch)
  cat(sprintf("\n!! %d filing(s) print ANOTHER COMPANY'S statement (%.1f%%).\n",
              nrow(em), 100 * nrow(em) / nrow(st)))
  cat("   Every arithmetic check passes on these - a parent's or affiliate's\n")
  cat("   statement is internally consistent - so they are only visible here.\n")
  cat(sprintf("   Of them, %d also foot cleanly and would look perfect.\n",
              sum(em$status == "ok")))
  print(as.data.frame(em |> count(coname, entity_named, sort = TRUE)), row.names = FALSE)
}

if (!all(is.na(st$sample_group))) {
  cat("\n--- does it foot, by sample group ---\n")
  print(table(sample = st$sample_group, status = st$status))
  for (g in sort(unique(st$sample_group))) {
    sg <- st |> filter(sample_group == g)
    cat(sprintf("%-20s %5d filings  %5.1f%% clean  %5d in the scan queue\n",
                g, nrow(sg), 100 * mean(sg$status == "ok"),
                sum(sg$status != "ok")))
  }
  cat("'excluded' filings were transcribed before the screen existed. They are\n")
  cat("kept and labelled rather than deleted - the text cost tokens already,\n")
  cat("and a later decision may want them back.\n")
}

if (nrow(q)) {
  cat("\n--- scan queue (", nrow(q), " filings ) ---\n", sep = "")
  print(as.data.frame(q |> select(status, cik, coname, form, fdate,
                                  n_cols, n_ok, worst_diff)), row.names = FALSE)
} else {
  cat("\nscan queue empty - every filing filed so far adds up.\n")
}
cat("\nwrote", paste0(OD, "/footing_status.csv"), "and scan_queue.csv\n")
