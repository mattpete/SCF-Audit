## ============================================================================
## 001n  MAIN REPORTING ENTITY SCREEN                     step 001, substep n
## Decides, per CIK, whether the filer is a main reporting entity with publicly
## traded common equity - as opposed to a wholly-owned subsidiary that files
## only because it has public debt, or a cooperative with no traded shares.
## In : {DATA_PATH} comp_company.parquet, crsp_ccmlink.parquet,
##      crsp_stocknames.parquet   (read ONCE, here)
## Out: {SEC_DATA_PATH}/entity_screen.parquet  cik10 -> traded_equity
## ============================================================================
## WHY A SEPARATE SCREEN, WHEN 001m ALREADY FLAGS WRONG ENTITIES. They catch
## different things and neither subsumes the other:
##   001m  the statement printed is some OTHER company's - a parent's or an
##         affiliate's. Caught by the name above the table.
##   001n  the FILER itself is not a main reporting entity, even though the
##         statement printed is correctly its own.
## Alaska Airlines Inc is the case that proves the second is needed: 41 filings
## in the collected sample, every statement correctly its own, so 001m never
## fires - yet it is a wholly-owned subsidiary of Alaska Air Group and its
## 10-K is not a main reporting entity's. Only the equity test catches it.
##
## THE TEST, AND WHY THIS ONE. A wholly-owned subsidiary that files with the
## SEC does so because of registered public DEBT; it has no traded common
## stock. So: CIK -> Compustat gvkey -> CRSP permno, keep only a primary link,
## and require an ordinary-common-share code (shrcd 10 or 11) on a major
## exchange (exchcd 1, 2 or 3). That is the conventional CRSP/Compustat screen
## in accounting research, so the sample needs no separate defence, and it is
## also the condition under which the consequence tests are possible at all -
## returns, analyst forecasts and credit models all need traded equity.
##
## WHAT IT DROPS THAT IS *NOT* A SUBSIDIARY, which is a judgement call and so
## is recorded rather than hidden: a cooperative is its own main reporting
## entity but has no traded shares - Ace Hardware (retailer-owned) and Agway
## (farmer-owned) both fail. They are dropped on the same test because without
## traded equity they cannot support any consequence test either. `in_compustat`
## is carried so the two reasons stay separable.
##
## COMPUSTAT'S `cik` IS THE *CURRENT* CIK, AND THAT LOSES REAL COMPANIES.
## It is overwritten when a firm reorganises, so the CIK that actually filed is
## gone. Xerox Corp filed 111 reports under CIK 0000108772; Compustat holds
## only 0001770450, Xerox HOLDINGS Corp, created in the 2019 reorganisation, so
## the join found nothing and the screen dropped Xerox. Apache went the same
## way via its 2021 restructuring into APA. comp_funda carries a CIK per
## firm-year and might have been expected to help; it adds 42 CIKs in total, so
## it does not.
##
## So there is a SECOND path: a normalised company-name match against the CRSP
## names of firms that have ordinary common shares. On the filings that the CIK
## path loses, it recovers 13,562 - Xerox, Apache, Hertz, Dow Chemical,
## Southwest Gas, Northwest Natural Gas, Sinclair Broadcast, Aspen Technology -
## while still rejecting the things that should go: Pruco Life Insurance
## (Prudential's subsidiary), United Rentals North America (a subsidiary),
## Highwoods Realty LP and Regency Centers LP (REIT operating partnerships),
## commodity trusts and AEI income funds.
##
## THE SCREEN ERRS TOWARDS KEEPING, ON PURPOSE, because the two errors are not
## symmetric: a wrong KEEP costs transcription tokens and is recoverable at any
## time, while a wrong DROP removes a firm from the sample permanently and
## invisibly. A loose name match can therefore keep a firm it should not, and
## that is the cheaper mistake.
##
## CROSS-TRACK READ, DELIBERATELY ONE-OFF. The filing-text track keeps its data
## under SEC_DATA_PATH, apart from the XBRL track's DATA_PATH, so the two
## measurements share no storage. This script is the one place that reads
## DATA_PATH, and it writes its result into SEC_DATA_PATH - so the coupling is
## a one-time build, not a dependency at run time.
## ============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(arrow)
})

DP <- Sys.getenv("DATA_PATH");     stopifnot(nzchar(DP))
SD <- Sys.getenv("SEC_DATA_PATH"); stopifnot(nzchar(SD))
need <- c("comp_company.parquet", "crsp_ccmlink.parquet", "crsp_stocknames.parquet")
miss <- need[!file.exists(paste0(DP, need))]
if (length(miss)) stop("missing from DATA_PATH: ", paste(miss, collapse = ", "))

pad <- function(x) {
  i <- suppressWarnings(as.integer(x))
  ifelse(is.na(i), NA_character_, sprintf("%010d", i))
}

## EQUITY MUST BE CONTEMPORANEOUS WITH THE PANEL, NOT EVER. Asking whether a
## filer EVER had traded common shares kept Alabama Gas Corp, which was indeed
## NYSE-listed - until Energen became its holding company in 1985. For a panel
## that starts in 2002 that is worse than useless: it is exactly the wholly
## owned subsidiary the screen exists to remove, waved through on evidence from
## a quarter-century before the first filing. Same for Spire Alabama Inc, which
## is the same CIK renamed. So every equity window must still be open on or
## after the panel start.
PANEL_START <- as.Date("2002-01-01")

## ---- CIK -> gvkey ----------------------------------------------------------
cc <- read_parquet(paste0(DP, "comp_company.parquet")) |>
  filter(!is.na(cik)) |>
  mutate(cik10 = pad(cik)) |>
  filter(!is.na(cik10)) |>
  select(cik10, gvkey, comp_name = conm) |>
  distinct()

## ---- gvkey -> permno, primary links only -----------------------------------
## LU/LC are the researchable link types; linkprim P/C is the primary security,
## so a firm with several share classes is not counted once per class.
lk <- read_parquet(paste0(DP, "crsp_ccmlink.parquet")) |>
  filter(linktype %in% c("LU", "LC"), linkprim %in% c("P", "C")) |>
  ## an open link (NA end) is current; otherwise it must reach the panel
  filter(is.na(linkenddt) | as.Date(linkenddt) >= PANEL_START) |>
  select(gvkey, lpermno) |>
  distinct()

## ---- permno -> share code / exchange ---------------------------------------
sn <- read_parquet(paste0(DP, "crsp_stocknames.parquet")) |>
  filter(is.na(nameenddt) | as.Date(nameenddt) >= PANEL_START) |>
  select(permno, shrcd, exchcd, crsp_name = comnam) |>
  distinct()

## A CIK can map to several gvkeys and a gvkey to several permnos over time, so
## aggregate with any(): the question is whether this filer EVER had traded
## common equity, not whether it did on some particular date.
eq <- cc |>
  inner_join(lk, by = "gvkey", relationship = "many-to-many") |>
  inner_join(sn, by = c("lpermno" = "permno"), relationship = "many-to-many") |>
  group_by(cik10) |>
  summarise(gvkey      = first(gvkey),
            comp_name  = first(comp_name),
            crsp_name  = first(crsp_name),
            has_common = any(shrcd %in% c(10, 11)),
            on_exch    = any(exchcd %in% c(1, 2, 3)),
            .groups = "drop")

screen <- cc |>
  distinct(cik10, .keep_all = TRUE) |>
  select(cik10, comp_only_name = comp_name) |>
  full_join(eq, by = "cik10") |>
  mutate(in_compustat  = !is.na(coalesce(gvkey, "")) & nzchar(coalesce(gvkey, "")),
         traded_equity = coalesce(has_common & on_exch, FALSE),
         comp_name     = coalesce(comp_name, comp_only_name)) |>
  select(cik10, gvkey, comp_name, crsp_name, in_compustat,
         has_common, on_exch, traded_equity)

## ---- second path: normalised company name -> CRSP common-share universe ----
## Strips the legal-form words that carry no identity, so "DOW CHEMICAL CO /DE/"
## and "DOW CHEMICAL" meet. Applied to the filing inventory's own `coname`,
## which is what the filing was filed under, so it sees the historical name the
## CIK path has lost.
norm_name <- function(s) {
  s <- toupper(s)
  s <- gsub("&", " AND ", s, fixed = TRUE)
  s <- gsub("[^A-Z0-9 ]", " ", s)
  s <- gsub(paste0("\\b(THE|CORP|CORPORATION|INC|INCORPORATED|CO|COMPANY|LTD|",
                   "LIMITED|LP|LLC|PLC|HOLDINGS|HOLDING|GROUP|NEW|DE)\\b"), " ", s)
  trimws(gsub(" +", " ", s))
}

eq_names <- sn |> filter(shrcd %in% c(10, 11)) |>
  mutate(name_key = norm_name(crsp_name)) |>
  filter(nzchar(name_key)) |> distinct(name_key)

ip <- paste0(SD, "/inventory/filing_inventory.parquet")
if (file.exists(ip)) {
  filers <- read_parquet(ip) |>
    select(cik, coname) |> mutate(cik10 = pad(cik)) |>
    filter(!is.na(cik10)) |> distinct(cik10, coname) |>
    mutate(name_key = norm_name(coname),
           name_equity = name_key %in% eq_names$name_key) |>
    group_by(cik10) |>
    summarise(filed_as = first(coname), name_equity = any(name_equity),
              .groups = "drop")
  screen <- screen |> full_join(filers, by = "cik10") |>
    mutate(across(c(in_compustat, has_common, on_exch, traded_equity, name_equity),
                  ~ coalesce(.x, FALSE)))
} else {
  screen$filed_as <- NA_character_
  screen$name_equity <- FALSE
  warning("no inventory at ", ip, " - name-match path skipped, so the screen ",
          "will drop reorganised filers such as Xerox and Apache. Run 001a.")
}

## KEEP on either path. See the header: a wrong keep costs tokens, a wrong drop
## costs a firm, so the union is the right side to err on.
screen <- screen |>
  mutate(main_entity = traded_equity | name_equity) |>
  select(cik10, gvkey, comp_name, crsp_name, filed_as,
         in_compustat, has_common, on_exch, traded_equity, name_equity,
         main_entity)

write_parquet(screen, paste0(SD, "/entity_screen.parquet"))

cat("\n=== main reporting entity screen ===\n")
cat("CIKs in the screen:", nrow(screen), "\n")
cat(sprintf("  kept via the CIK link      : %6d\n", sum(screen$traded_equity)))
cat(sprintf("  kept via the name match too: %6d (of which %d ONLY by name)\n",
            sum(screen$name_equity), sum(screen$name_equity & !screen$traded_equity)))
cat(sprintf("  main_entity TRUE overall   : %6d (%.1f%%)\n",
            sum(screen$main_entity), 100 * mean(screen$main_entity)))
cat("\nA CIK absent from this table has no Compustat record AND no name match.\n")
cat("That is mostly trusts, funds, operating partnerships and subsidiaries, but\n")
cat("it is not proof: treat absence as 'drop by default, checkable', not as a\n")
cat("verified finding.\n")
cat("\nwrote ", SD, "/entity_screen.parquet\n", sep = "")
