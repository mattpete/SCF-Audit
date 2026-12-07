## ============================================================================
## 004d  DRAW A HAND-CHECK SAMPLE                        step 004, check and requeue
## Picks transcribed statements at random and writes a sheet to fill in by eye,
## one row per statement, plus that statement's numbers as a small csv to read
## beside the filing.
## In : 003b-line-items/      every statement transcribed so far
##      003b-footing-checks/  so the sheet carries what the arithmetic said
##      003a-extract-batches/*/manifest.csv   to name the text file that was read
## Out: 004-extract-status/hand-checks/checks_{who}.csv   the sheet, APPEND ONLY
##      004-extract-status/hand-checks/lines/{accession}.csv  the numbers
## ============================================================================
## WHY THIS EXISTS. The three footing identities say a statement is internally
## consistent, not that it matches the page. A line read into the wrong period
## column, a caption copied loosely, a line skipped whose amount happens to sit
## in a subtotal the model also copied - all three foot. The only way to know
## the error rate is to read filings and score them, and the only way the score
## means anything is for the filings to be drawn rather than chosen.
##
## WHAT THE SAMPLE CAN AND CANNOT SAY. The 953 statements transcribed so far
## are NOT a random slice of the corpus: 003a hands out work by CIK, so whole
## firms arrive at once and a few firms dominate (Adams Resources alone is 93
## of the 953). A random draw from this pool therefore measures how accurately
## THESE statements were transcribed - which is the question - and says nothing
## about coverage across the corpus. Set PER_FIRM to cap how many statements
## one firm can contribute if you would rather spread the draw across firms.
##
## WHY APPEND ONLY, AND PER PERSON. The sheet holds human judgements that
## cannot be regenerated, so nothing already in it is ever rewritten and a
## filing already drawn is never drawn again. Two people check at once, so each
## writes their own file, same as the progress logs.
##
## CONFIG (env)
##   N         how many to draw            (default 30)
##   SEED      the draw seed, recorded in each row (default today's date)
##   PER_FIRM  max statements per firm, 0 = no cap   (default 0)
##   ADD       comma-separated accessions to add as ad-hoc rows, not drawn
## ============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(arrow); library(readr); library(tidyr)
})

N        <- as.integer(Sys.getenv("N", "30"))
SEED     <- as.integer(Sys.getenv("SEED", format(Sys.Date(), "%Y%m%d")))
PER_FIRM <- as.integer(Sys.getenv("PER_FIRM", "0"))
ADD      <- Sys.getenv("ADD", "")
WHO      <- tolower(Sys.getenv("SCF_WHO")); stopifnot(nzchar(WHO))

SD <- Sys.getenv("SEC_DATA_PATH"); stopifnot(nzchar(SD))
LD <- paste0(SD, "/003b-line-items")
FD <- paste0(SD, "/003b-footing-checks")
BD <- paste0(SD, "/003a-extract-batches")
OD <- paste0(SD, "/004-extract-status/hand-checks")
if (!dir.exists(LD)) stop("nothing transcribed yet: no ", LD)
dir.create(paste0(OD, "/lines"), recursive = TRUE, showWarnings = FALSE)

SHEET <- paste0(OD, "/checks_", WHO, ".csv")

## ---- 1. the pool: one row per transcribed statement ------------------------
L <- open_dataset(LD) |> collect()

pool <- L |>
  group_by(accession, cik, coname, form, fdate, rdate, statement) |>
  summarise(n_lines = n_distinct(line_order),
            n_cols  = n_distinct(col_order),
            .groups = "drop")

## what the arithmetic said, folded to one word per filing, so a hand-fail can
## be read against whether the footing tests had already flagged it
if (dir.exists(FD)) {
  OK <- c("foots", "foots (no roll-forward printed)")
  fv <- open_dataset(FD) |> collect() |>
    group_by(accession) |>
    summarise(foot = if (all(verdict %in% OK)) "foots"
                     else if (any(verdict == "not testable")) "no_subtotal"
                     else "arithmetic",
              .groups = "drop")
  pool <- left_join(pool, fv, by = "accession")
} else pool$foot <- NA_character_

## which text file the model actually read, so the check is against that and
## not against a filing re-fetched later and possibly a different document
man <- list.files(BD, pattern = "^manifest\\.csv$", recursive = TRUE,
                  full.names = TRUE)
mf <- bind_rows(lapply(man, function(p) {
  m <- suppressMessages(read_csv(p, col_types = cols(.default = "c")))
  m$batch <- basename(dirname(p)); m
})) |>
  mutate(src = paste0(BD, "/", batch, "/src/c",
                      sprintf("%03d", as.integer(idx)), ".txt")) |>
  select(accession, batch, src) |>
  distinct(accession, .keep_all = TRUE)
pool <- left_join(pool, mf, by = "accession")

## ---- 2. don't redraw anything already on the sheet -------------------------
done <- character(0)
if (file.exists(SHEET)) {
  done <- suppressMessages(read_csv(SHEET, col_types = cols(.default = "c")))$accession
}
avail <- pool |> filter(!accession %in% done)

## ---- 3. the draw -----------------------------------------------------------
set.seed(SEED)
if (PER_FIRM > 0) {
  ## a cap is applied by shuffling first and taking the first PER_FIRM rows of
  ## each firm, so which statements survive the cap is itself random
  avail <- avail |> slice_sample(prop = 1) |> group_by(cik) |>
    slice_head(n = PER_FIRM) |> ungroup()
}
take <- min(N, nrow(avail))
drawn <- avail |> slice_sample(n = take) |> mutate(draw = "random")

## ad-hoc rows: a filing checked because you happened to look at it. Kept in
## the same sheet but labelled, so the random rows can be counted on their own.
if (nzchar(ADD)) {
  acc <- trimws(strsplit(ADD, ",")[[1]])
  acc <- setdiff(acc, c(done, drawn$accession))
  miss <- setdiff(acc, pool$accession)
  if (length(miss)) stop("not in the line-item store: ", paste(miss, collapse = ", "))
  drawn <- bind_rows(drawn, pool |> filter(accession %in% acc) |>
                              mutate(draw = "adhoc"))
}
## ---- 4. the sheet ----------------------------------------------------------
## The four flags are the failure modes the footing tests cannot see, so a row
## says WHICH way a statement was misread rather than only that it was.
## Appended, never rewritten: the sheet holds judgements nothing can regenerate.
if (nrow(drawn)) {
  rows <- drawn |>
    transmute(drawn_on = as.character(Sys.Date()), draw, seed = SEED,
              cik, coname, form, period_end = as.character(rdate),
              accession, statement, n_lines, n_cols, foot, batch, src,
              checker = "", checked_on = "", verdict = "",
              lines_missing = "", amount_wrong = "", wrong_column = "",
              caption_loose = "", note = "") |>
    arrange(coname, period_end)
  write_csv(rows, SHEET, append = file.exists(SHEET), na = "")
}

## ---- 5. the numbers, one small csv per drawn statement ---------------------
## Laid out the way the filing prints it - one row per line, one column per
## period, in print order - because the check is a two-column comparison by
## eye and the store's long shape (one row per line x period) does not line up
## against the page. Printed figures, not rescaled dollars: a scale error and a
## digit error look identical once everything is in dollars.
## Rewritten for every row on the sheet, not just the new ones, so a statement
## re-transcribed since it was drawn is checked against what is in the store now.
for (a in unique(c(done, drawn$accession))) {
  one <- L |> filter(accession == a)
  if (!nrow(one)) next
  hd  <- one |> distinct(col_order, col_heading) |> arrange(col_order)
  one |>
    mutate(col_heading = factor(col_heading, levels = hd$col_heading)) |>
    select(line_order, line_label, scale, col_heading, value_printed) |>
    ## two rows sharing a line_order is the row_overcount case, so show both in
    ## the cell rather than silently keeping the first and hiding the duplicate
    pivot_wider(names_from = col_heading, values_from = value_printed,
                values_fn = function(x) {
                  x <- unique(as.character(x[!is.na(x)]))
                  if (!length(x)) NA_character_ else paste(x, collapse = " | ")
                }) |>
    arrange(line_order) |>
    write_csv(paste0(OD, "/lines/", a, ".csv"), na = "")
}

cat("drew", sum(drawn$draw == "random"), "at random",
    if (any(drawn$draw == "adhoc")) paste("+", sum(drawn$draw == "adhoc"), "ad hoc") else "",
    "\n  seed      ", SEED,
    "\n  pool      ", nrow(pool), "transcribed,", nrow(avail), "not yet checked",
    "\n  sheet     ", SHEET,
    "\n  numbers   ", paste0(OD, "/lines/"),
    "\n")

## ---- validation, run by hand ----------------------------------------------
## Redrawing must never hand back a filing already on the sheet:
##   N=5 Rscript 001-sec-filing-extraction/004d-draw-check-sample.R   # twice
##   # the second draw's accessions must not intersect the first's
