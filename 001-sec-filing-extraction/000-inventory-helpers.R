## 000 -- INVENTORY HELPERS
##
## source("001-sec-filing-extraction/000-inventory-helpers.R")
##
## Everything two people need to work through the inventory at the same time
## without stepping on each other. Four functions:
##
##   inv()                  the inventory, as 001a last built it
##   inv_todo(stage, n)     your next n filings that still need doing
##   inv_log(rows, stage)   record that you did them -- APPENDS TO YOUR FILE
##   inv_progress()         who has done what
##
## THE ONE RULE: inv_log writes only to progress_{SCF_WHO}.csv. Nobody ever
## writes the inventory parquet, and nobody ever writes anyone else's log, so
## there is no file two machines can both edit. OneDrive's failure mode here
## is silent -- it makes a second copy named after the machine and one
## person's work vanishes without an error -- so this is not a style
## preference, it is the whole reason the logs exist.
##
## Re-run 001a whenever you want the inventory to reflect the logs. The logs
## are the record; the parquet is a cached join of them.

suppressPackageStartupMessages({
  library(dplyr); library(arrow); library(readr)
})

.sec_dir <- function() {
  s <- Sys.getenv("SEC_DATA_PATH")
  if (!nzchar(s)) stop("SEC_DATA_PATH is empty -- run from the repo root so ",
                       ".Renviron loads.")
  paste0(s, "/001a-filing-inventory")
}

## WHO AM I. Set SCF_WHO in your own .Renviron, e.g. SCF_WHO = "matt".
## Deliberately NOT defaulted to the OS username: a wrong default would write
## into a log nobody is reading and the work would look undone.
who_am_i <- function() {
  w <- Sys.getenv("SCF_WHO")
  if (!nzchar(w)) stop(
    "SCF_WHO is not set. Add a line to your .Renviron at the repo root:\n",
    '  SCF_WHO = "matt"      (or "andrew")\n',
    "then restart R. This names your progress log and decides which filings ",
    "are yours.")
  w
}

inv <- function() {
  p <- paste0(.sec_dir(), "/filing_inventory.parquet")
  if (!file.exists(p)) stop("No inventory at ", p,
    " -- run 001a-build-filing-inventory.R first.")
  read_parquet(p)
}

## YOUR NEXT N FILINGS.
## Defaults to your own assignment, in batch order, in sample, one row per
## accession (co-registrant copies excluded -- same text, fetched once).
##
## `stage = "collect"` gives filings with no chunk text yet.
## `stage = "extract"` gives filings whose text is collected but not yet
## turned into JSON, which is the in-harness step.
##
## A filing logged `notext` is NOT still to collect. It was scanned and holds
## no printed statement - most are 10-K/A and 10-Q/A amendments, which usually
## amend one item and do not reprint the financials. Leaving them in the queue
## is what wedged the first full run: 24,572 of them sat at the head of the
## claim and were re-scanned on every wave, so the frontier advanced ~500
## filings per 18-minute wave instead of 24,000 per 90, and the 70,398 filings
## behind them (the newest filers, every CIK above ~1.55M) were never reached.
## THE LOGS OVERRULE THE CACHE, BECAUSE THE CACHE GOES STALE AND HANDING OUT
## WORK TWICE IS EXPENSIVE. inv() reads filing_inventory.parquet, which is a
## cached join rebuilt by 001a; the append-only progress logs are the source of
## truth and the cache knows nothing of them until it is rebuilt. Claiming two
## batches without a rebuild in between therefore returned THE SAME filings -
## measured at a 500 of 500 overlap on the second 500-statement wave, caught
## only because the manifests were compared by hand. So the logs are now
## subtracted here as well. Rebuilding with 001a is still worth doing (it is
## what makes inv_progress() accurate), but forgetting it no longer costs a
## wave of transcription.
.logged <- function(stages) {
  d <- paste0(.sec_dir(), "/logs")
  fs <- list.files(d, pattern = "^progress_.*[.]csv$", full.names = TRUE)
  if (!length(fs)) return(character())
  out <- unlist(lapply(fs, function(f) {
    x <- tryCatch(suppressWarnings(readr::read_csv(
      f, show_col_types = FALSE,
      col_types = readr::cols(.default = readr::col_character()))),
      error = function(e) NULL)
    if (is.null(x) || !all(c("accession", "stage") %in% names(x))) return(character())
    x$accession[x$stage %in% stages]
  }), use.names = FALSE)
  unique(out[!is.na(out)])
}

## MAIN REPORTING ENTITIES ONLY, WHEN THE SCREEN EXISTS. 001b decides, per CIK,
## whether the filer has common equity traded during the panel - which is what
## separates a main reporting entity from a wholly-owned subsidiary filing only
## because of registered public debt. Applied HERE rather than after collection
## because it is 39.9% of the remaining filings: about 2.6 billion transcription
## tokens not spent on statements that would be dropped from the sample anyway.
## No screen file => no screening, and inv_todo behaves as before.
## The screen sits in its own 001b-entity-screen/ folder, not under 001a-filing-inventory/ where
## .sec_dir() points: it is not inventory data and 001b writes it there. Using
## .sec_dir() here found nothing, and because "no file means no screening" is
## the intended fallback it failed SILENTLY - the claim step simply kept
## offering subsidiaries. Hence the message below: a screen that is not loaded
## must say so rather than look like a screen that passed everything.
##
## IT GATES ON `in_extract_scope`, NOT `main_entity`, AND THE DIFFERENCE IS THE
## POINT. `main_entity` answers "does this filer have listed shares", which is
## an ANALYSIS filter for anything needing a share price. `in_extract_scope`
## answers "is this filing worth paying to transcribe", and it also admits the
## debt-only utility operating companies: they have bondholders, covenants and
## a credit rating, CFO is a direct covenant input, and they are a sample in
## their own right rather than contamination. See 001b's header. Gating on
## `main_entity` here would spend the decision twice and lose that sample.
.in_scope_ciks <- function(quiet = FALSE) {
  p <- paste0(Sys.getenv("SEC_DATA_PATH"), "/001b-entity-screen/entity_screen.parquet")
  if (!file.exists(p)) {
    if (!quiet) message("inv_todo: no entity screen at ", p,
                        " -- NOT screening to main reporting entities. Run 001b.")
    return(NULL)
  }
  s <- tryCatch(arrow::read_parquet(p), error = function(e) NULL)
  if (is.null(s) || !"cik10" %in% names(s)) {
    if (!quiet) message("inv_todo: entity screen at ", p, " is unusable -- NOT screening.")
    return(NULL)
  }
  ## a screen built before the debt-only group existed has only main_entity
  col <- if ("in_extract_scope" %in% names(s)) "in_extract_scope" else "main_entity"
  if (!col %in% names(s)) {
    if (!quiet) message("inv_todo: entity screen has neither in_extract_scope ",
                        "nor main_entity -- NOT screening.")
    return(NULL)
  }
  if (!quiet && col == "main_entity")
    message("inv_todo: screen predates the debt-only group; gating on ",
            "main_entity. Re-run 001b to include the debt-only utilities.")
  s$cik10[which(s[[col]])]
}

## `main_only` was the old name for `in_scope` and meant listed equity only.
## It is still accepted so instructions written before the debt-only group are
## not silently wrong, but it now selects the same thing as `in_scope`.
inv_todo <- function(stage = c("collect", "extract"), n = 250,
                     mine_only = TRUE, who = NULL, in_scope = TRUE,
                     main_only = NULL) {
  stage <- match.arg(stage)
  if (!is.null(main_only)) in_scope <- main_only
  w <- if (is.null(who)) who_am_i() else who
  d <- inv() |> filter(in_sample, collect_primary)
  if (mine_only) d <- d |> filter(assigned_to == w)
  if (in_scope) {
    keep <- .in_scope_ciks()
    if (!is.null(keep))
      d <- d |> mutate(.cik10 = sprintf("%010d", suppressWarnings(as.integer(cik)))) |>
        filter(.cik10 %in% keep) |> select(-.cik10)
  }
  ## tolerate an inventory parquet built before the notext stage existed
  if (!"no_text" %in% names(d)) d$no_text <- FALSE
  d <- if (stage == "collect") d |> filter(!collected, !no_text)
       else                    d |> filter(collected, !extracted)
  ## a filing already logged at this stage is done whatever the cache says
  done <- .logged(if (stage == "collect") c("collected", "notext") else "extracted")
  if (length(done)) d <- d |> filter(!accession %in% done)
  d |> arrange(batch, cik, period_end) |> head(n)
}

## RECORD WHAT YOU DID. `rows` is a frame carrying at least accession and cik
## -- pass the frame inv_todo gave you, or a subset of it.
##
## Appends; never rewrites. An accession logged twice is fine: 001a keeps the
## latest entry per (accession, cik, stage).
##
## THREE STAGES, and the third is a negative result worth keeping:
##   collected  text was found and filed
##   extracted  that text has been turned into JSON in harness
##   notext     the filing WAS scanned and holds no printed statement, so it
##              is finished, not pending. Recording it is what keeps the
##              collect queue moving (see inv_todo), and it is also a finding
##              in its own right: most are amendments that never reprint the
##              financials. `note` carries the wave that established it, so a
##              later pass can retry a set by name if the locator improves.
inv_log <- function(rows, stage = c("collected", "extracted", "notext"),
                    locate_how = NA_character_, n_blocks = NA_integer_,
                    note = NA_character_) {
  stage <- match.arg(stage)
  stopifnot(all(c("accession", "cik") %in% names(rows)))
  w <- who_am_i()
  dir.create(paste0(.sec_dir(), "/logs"), showWarnings = FALSE, recursive = TRUE)
  p <- paste0(.sec_dir(), "/logs/progress_", w, ".csv")
  ## EVERY COLUMN MUST APPEAR, ALWAYS, EVEN WHEN EMPTY. This used to be
  ## `rep(locate_how, nrow(rows))`, and a caller passing a column that did not
  ## exist - say `rows$locate_how` after a join silently suffixed it to
  ## locate_how.x - passed NULL, `rep(NULL, n)` is NULL, and the tibble came
  ## out with that column MISSING rather than NA. The log then had 6 columns
  ## instead of 8, and because write_csv(append = TRUE) does not check the
  ## header, the next correct call would have written 8 values under a
  ## 6-column header and corrupted the shared progress file. Measured: the
  ## first run of 001i wrote 299 such rows.
  fill <- function(v, n, empty) {
    if (length(v) == n) return(v)
    if (length(v) == 0) return(rep(empty, n))
    if (length(v) == 1) return(rep(v, n))
    stop("inv_log: expected ", n, " values, got ", length(v), call. = FALSE)
  }
  n <- nrow(rows)
  new <- tibble(
    accession  = rows$accession,
    cik        = rows$cik,
    who        = w,
    stage      = stage,
    when       = Sys.Date(),
    locate_how = fill(locate_how, n, NA_character_),
    n_blocks   = fill(n_blocks,   n, NA_integer_),
    note       = fill(note,       n, NA_character_)
  )

  ## and refuse to append a frame whose columns do not match what is already
  ## in the file, because that is the one failure write_csv cannot catch
  if (file.exists(p)) {
    hdr <- names(readr::read_csv(p, n_max = 0, show_col_types = FALSE))
    if (!identical(hdr, names(new)))
      stop("inv_log: ", basename(p), " has columns [", paste(hdr, collapse = ", "),
           "] but this call would append [", paste(names(new), collapse = ", "),
           "]. Appending would corrupt the log. Fix the caller, or move the ",
           "old file aside if its schema is the stale one.", call. = FALSE)
  }
  ## append = file exists; write_csv handles the header either way
  write_csv(new, p, append = file.exists(p))
  cat("logged", nrow(new), stage, "to", basename(p), "\n")
  invisible(new)
}

## WHERE EVERYONE IS.
inv_progress <- function() {
  d <- inv()
  tot <- d |> filter(in_sample, collect_primary)
  cat(sprintf("in sample, one row per filing: %s\n",
      format(nrow(tot), big.mark = ",")))
  ## NOTE the output columns are n_collected / n_extracted, NOT collected.
  ## summarise() evaluates in order, so naming the count `collected` makes
  ## the next line's mean(collected) read the COUNT, not the flag -- which
  ## printed "1000.0%" the first time this ran.
  if (!"no_text" %in% names(tot)) tot$no_text <- FALSE
  print(tot |> group_by(assigned_to) |>
    summarise(filings = dplyr::n(), batches = max(batch),
              pct_collected = sprintf("%.2f%%", 100 * mean(collected)),
              n_collected = sum(collected), n_extracted = sum(extracted),
              n_no_text = sum(no_text),
              n_pending = sum(!collected & !no_text),
              .groups = "drop") |> as.data.frame())
  lg <- list.files(paste0(.sec_dir(), "/logs"), pattern = "\\.csv$",
                   full.names = TRUE)
  if (length(lg)) {
    all <- bind_rows(lapply(lg, read_csv, show_col_types = FALSE,
                            progress = FALSE))
    cat("\nlog entries by person and day:\n")
    print(all |> count(who, stage, when) |> arrange(desc(when)) |>
          head(10) |> as.data.frame())
  }
  invisible(NULL)
}

## ============================ Validation ============================
if (FALSE) {

  ## 1. assignment is stable: re-running 001a must not move a CIK between
  ##    people, because it is a function of the CIK and nothing else.
  d <- inv()
  stopifnot(all(d$assigned_to ==
    c("matt", "andrew")[(as.integer(d$cik) %% 2) + 1]))

  ## 2. the split is roughly even and whole firms stay together
  d |> count(assigned_to)
  d |> group_by(cik) |> summarise(n = n_distinct(assigned_to)) |>
    count(n)   ## must be 1 for every CIK

  ## 3. a round trip: claim ten, log them, rebuild, confirm they read back
  ##    as collected. Run 001a again between the log and the check.
  b <- inv_todo("collect", n = 10)
  inv_log(b, "collected", locate_how = "test", n_blocks = 3L)
  ## source 001a here, then:
  ## inv() |> filter(accession %in% b$accession) |> count(collected)
}
