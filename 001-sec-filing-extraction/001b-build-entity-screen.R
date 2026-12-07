## ============================================================================
## 001b  MAIN REPORTING ENTITY SCREEN                     step 001, build the filing list
## Decides, per CIK, whether the filer is a main reporting entity with publicly
## traded common equity - as opposed to a wholly-owned subsidiary that files
## only because it has public debt, or a cooperative with no traded shares.
## In : {DATA_PATH} comp_company.parquet, crsp_ccmlink.parquet,
##      crsp_stocknames.parquet   (read ONCE, here)
## Out: {SEC_DATA_PATH}/001b-entity-screen/entity_screen.parquet  cik10 -> traded_equity
## ============================================================================
## WHY A SEPARATE SCREEN, WHEN 004b ALREADY FLAGS WRONG ENTITIES. They catch
## different things and neither subsumes the other:
##   001b  the statement printed is some OTHER company's - a parent's or an
##         affiliate's. Caught by the name above the table.
##   001b  the FILER itself is not a main reporting entity, even though the
##         statement printed is correctly its own.
## Alaska Airlines Inc is the case that proves the second is needed: 41 filings
## in the collected sample, every statement correctly its own, so 004b never
## fires - yet it is a wholly-owned subsidiary of Alaska Air Group and its
## 10-K is not a main reporting entity's. Only the equity test catches it.
##
## THE TEST, AND WHY THIS ONE. A wholly-owned subsidiary that files with the
## SEC does so because of registered public DEBT; it has no traded common
## stock. So: CIK -> Compustat gvkey -> CRSP permno, keep only a primary link,
## and require ordinary common shares on a major exchange (exchcd 1, 2 or 3).
## That is also the condition under which the consequence tests are possible at
## all - returns, analyst forecasts and credit models all need traded equity.
##
## SHRCD 10/11 IS THE WRONG BAND AND COST 1,412 LISTED FILERS. The first build
## used shrcd %in% c(10, 11), which is the conventional CRSP screen in
## asset-pricing work - but that screen answers a different question. It keeps
## only US-incorporated operating-company common stock, and so it dropped:
##   shrcd 12  998 filers  ordinary common, incorporated outside the US
##                         (IMAX, Vista Gold, Jewett-Cameron, Stake Technology)
##   shrcd 18  361 filers  REIT in corporate form
##                         (CBL & Associates, Omega Healthcare, Tanger, Dynex)
##   shrcd 48   79 filers  REIT in trust form, shares of beneficial interest
##                         (Vornado, InnSuites, Senior Housing, AMB Property)
## Vornado Realty Trust is an S&P 500 constituent. Every one of these trades on
## NYSE, AMEX or Nasdaq and not one is a wholly-owned subsidiary, which is the
## thing the screen exists to remove. So the band is now ORDINARY COMMON of any
## domicile, REITs included, read off the share code's own structure rather than
## a hard-coded pair:
##   shrcd %/% 10 == 1  ordinary common       (status 2 = non-US, 8 = REIT)
##   shrcd == 48        REIT in trust form - the same animal as 18, and keeping
##                      one organisational form while dropping the other would
##                      be arbitrary. This one is a judgement call, not Matt's
##                      instruction, so it is named here to be overruled.
##
## THREE BANDS ARE FLAGGED BUT NOT KEPT (Matt, 2026-11-29: "ordinary common
## shares and those listed on NYSE/AMSE/NASDAQ. Not sure about closed end funds
## or ADRs"). They are carried as their own columns so the decision can change
## without re-running the WRDS pull:
##   eq_cef   85 filers, 12,974 filings  closed-end funds (shrcd status 4 or 5)
##   eq_adr   85 filers,  4,375 filings  ADRs (shrcd 3x) - mostly 20-F filers
##   eq_unit 221 filers, 25,539 filings  publicly traded partnerships (7x)
##                       (Alliance Resource Partners, Star Gas Partners)
## The partnerships are the band most likely to be wanted later: they are main
## reporting entities with traded equity, they are simply not common shares.
##
## THE EXCHANGE TEST MUST BE ON THE SAME SECURITY. The first build asked
## any(is_common) AND any(on_exchange) separately, which passes a filer whose
## common shares are unlisted and whose exchange listing is some other
## security. The two conditions are now evaluated on the same CRSP row.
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
## CRSP's share code is two digits carrying two different facts, and reading
## them apart is what the first build got wrong. First digit = security type
## (1 ordinary common, 2 certificate, 3 ADR, 4 share of beneficial interest,
## 7 unit); second digit = special status (2 incorporated outside the US,
## 4 or 5 closed-end fund, 8 REIT). So 12 and 18 are ordinary common just as
## much as 10 is.
MAJOR_EXCH <- c(1, 2, 3)          # NYSE, AMEX, Nasdaq
sn <- read_parquet(paste0(DP, "crsp_stocknames.parquet")) |>
  filter(is.na(nameenddt) | as.Date(nameenddt) >= PANEL_START) |>
  select(permno, shrcd, exchcd, crsp_name = comnam) |>
  distinct() |>
  mutate(sh_type   = shrcd %/% 10,
         sh_status = shrcd %%  10,
         listed    = exchcd %in% MAJOR_EXCH,
         ## the bands, mutually exclusive, closed-end status taking precedence
         ## over type because a closed-end fund in common-share form is still
         ## an investment company
         is_cef    = sh_status %in% c(4, 5),
         is_common = sh_type == 1 & !is_cef,
         is_reit_sbi = shrcd == 48,
         is_adr    = sh_type == 3 & !is_cef,
         is_unit   = sh_type == 7 & !is_cef,
         ## KEEP band, per Matt: ordinary common of any domicile, REITs in
         ## either organisational form
         is_keep   = is_common | is_reit_sbi)

## A CIK can map to several gvkeys and a gvkey to several permnos over time, so
## aggregate with any(): the question is whether this filer EVER had traded
## common equity, not whether it did on some particular date.
## Each flag is any(band AND listed) on the SAME row - see the header. The
## non-kept bands are summarised too so the three deferred decisions can be
## counted and switched on from this table alone.
eq <- cc |>
  inner_join(lk, by = "gvkey", relationship = "many-to-many") |>
  inner_join(sn, by = c("lpermno" = "permno"), relationship = "many-to-many") |>
  group_by(cik10) |>
  summarise(gvkey      = first(gvkey),
            comp_name  = first(comp_name),
            crsp_name  = first(crsp_name),
            has_common = any(is_common   & listed),
            has_reit   = any(is_reit_sbi & listed),
            eq_cef     = any(is_cef      & listed),
            eq_adr     = any(is_adr      & listed),
            eq_unit    = any(is_unit     & listed),
            on_exch    = any(listed),
            shrcds     = paste(sort(unique(shrcd)), collapse = "/"),
            .groups = "drop")

screen <- cc |>
  distinct(cik10, .keep_all = TRUE) |>
  select(cik10, comp_only_name = comp_name) |>
  full_join(eq, by = "cik10") |>
  mutate(in_compustat  = !is.na(coalesce(gvkey, "")) & nzchar(coalesce(gvkey, "")),
         traded_equity = coalesce(has_common | has_reit, FALSE),
         comp_name     = coalesce(comp_name, comp_only_name)) |>
  select(cik10, gvkey, comp_name, crsp_name, in_compustat, shrcds,
         has_common, has_reit, eq_cef, eq_adr, eq_unit, on_exch, traded_equity)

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

## Same band as the CIK path, and listed on the same row - otherwise the two
## paths would disagree about what counts, and a firm recovered by name could
## enter on evidence the CIK path would have rejected.
eq_names <- sn |> filter(is_keep, listed) |>
  mutate(name_key = norm_name(crsp_name)) |>
  filter(nzchar(name_key)) |> distinct(name_key)

ip <- paste0(SD, "/001a-filing-inventory/filing_inventory.parquet")
if (file.exists(ip)) {
  invf <- read_parquet(ip) |>
    select(cik, coname, sic2) |> mutate(cik10 = pad(cik)) |>
    filter(!is.na(cik10))
  ## the filer's usual industry, for the debt-only group below. Modal rather
  ## than first: a filer's SIC can change across 20 years of filings and the
  ## first one is whichever year sorts first, not the one that describes it.
  modal_sic <- invf |> filter(!is.na(sic2)) |> count(cik10, sic2) |>
    group_by(cik10) |> slice_max(n, n = 1, with_ties = FALSE) |>
    ungroup() |> select(cik10, sic2)
  filers <- invf |> distinct(cik10, coname) |>
    mutate(name_key = norm_name(coname),
           name_equity = name_key %in% eq_names$name_key) |>
    group_by(cik10) |>
    summarise(filed_as = first(coname), name_equity = any(name_equity),
              .groups = "drop") |>
    left_join(modal_sic, by = "cik10")
  ## EVERY LOGICAL COLUMN GOES IN THIS across(). A column left out comes back
  ## NA for CIKs that only the inventory knows about, and NA poisons any later
  ## sum or filter silently - the same defect that bit old-code/001b line 382.
  screen <- screen |> full_join(filers, by = "cik10") |>
    mutate(across(c(in_compustat, has_common, has_reit, eq_cef, eq_adr,
                    eq_unit, on_exch, traded_equity, name_equity),
                  ~ coalesce(.x, FALSE)))
} else {
  screen$filed_as <- NA_character_
  screen$name_equity <- FALSE
  screen$sic2 <- NA_character_
  warning("no inventory at ", ip, " - name-match path skipped, so the screen ",
          "will drop reorganised filers such as Xerox and Apache. Run 001a.")
}

## KEEP on either path. See the header: a wrong keep costs tokens, a wrong drop
## costs a firm, so the union is the right side to err on.
## TWO DIFFERENT QUESTIONS, AND CONFLATING THEM WAS THE ORIGINAL MISTAKE.
##   main_entity       does this filer have listed shares? Use it to FILTER,
##                     in the analysis, for anything needing a stock price.
##   in_extract_scope  is this filing worth paying to transcribe?
## The first build used one column for both, which silently turned a sample
## screen into a spending gate and threw away a population worth studying.
##
## WHY DEBT-ONLY FILERS ARE A SAMPLE, NOT WASTE (Matt, 2026-11-29: "if they
## have public debt... that could be a good outcome to test. Maybe we just
## know to filter out for stock return tests"). A wholly-owned subsidiary with
## registered public debt has bondholders, covenants and a credit rating, and
## CFO is a direct covenant input. It has no equity analysts and no share
## price, so the cash flow statement carries relatively MORE of what its only
## investors can see. It also makes the project's question cross-sectional:
## do debt-only filers show more silent revisions because nobody is watching,
## or fewer because the statement matters more to the people who are? Either
## answer is a result.
##
## ONLY THE UTILITIES ARE TAKEN, AND THE REASON IS IDENTIFICATION, NOT COST.
## Among filers with no listed equity, the ones in operating industries cannot
## be told apart with anything staged here. The largest filings in that group
## are NBCUniversal Media LLC and Hughes Satellite Systems - exactly the case
## above - sitting beside HealthLynked, Propanc Biopharma and MariMed, which
## are micro-caps quoted over the counter and not the case at all. Both kinds
## file 1,000KB+ 10-Ks and neither appears in CRSP, so size does not separate
## them and the equity data cannot. Settling it needs a bond dataset (Mergent
## FISD) to confirm registered public debt; that is not staged.
##
## SIC 49 is the one slice where the question answers itself: a regulated
## utility operating company with no traded shares is debt-financed by
## construction - Tucson Electric Power, Texas-New Mexico Power, Atlantic City
## Electric, Old Dominion Electric Cooperative. 393 filers, 11,591 filings,
## median 319KB of text against 126KB for the rest of the excluded pile, which
## is what a real operating business looks like. ~0.1bn tokens against the
## 4.0bn the listed sample costs.
##
## These are also the firms accounting papers routinely drop. Here that is the
## point: they are a deliberately chosen debt-financed sample, labelled as
## such, not an equity sample with contamination left in.
DEBT_ONLY_SIC <- "49"

screen <- screen |>
  mutate(main_entity = traded_equity | name_equity,
         ## the three deferred bands, TRUE only where they would ADD the filer.
         ## Switching one on later means main_entity | would_add_<band>, with
         ## no WRDS pull: that is the whole reason they are columns.
         would_add_cef  = eq_cef  & !main_entity,
         would_add_adr  = eq_adr  & !main_entity,
         would_add_unit = eq_unit & !main_entity,
         ## no listed equity, regulated utility => debt-financed by construction
         debt_only = !main_entity & coalesce(sic2, "") == DEBT_ONLY_SIC,
         sample_group = case_when(main_entity ~ "listed equity",
                                  debt_only   ~ "debt-only utility",
                                  TRUE        ~ "excluded"),
         in_extract_scope = main_entity | debt_only) |>
  select(cik10, gvkey, comp_name, crsp_name, filed_as, sic2, shrcds,
         in_compustat, has_common, has_reit, on_exch, traded_equity,
         name_equity, main_entity, debt_only, sample_group, in_extract_scope,
         eq_cef, eq_adr, eq_unit, would_add_cef, would_add_adr, would_add_unit)

write_parquet(screen, paste0(SD, "/001b-entity-screen/entity_screen.parquet"))

cat("\n=== main reporting entity screen ===\n")
cat("CIKs in the screen:", nrow(screen), "\n")
cat(sprintf("  ordinary common, listed    : %6d\n", sum(screen$has_common)))
cat(sprintf("  REIT in trust form (48)    : %6d (of which %d ONLY by that code)\n",
            sum(screen$has_reit), sum(screen$has_reit & !screen$has_common)))
cat(sprintf("  kept via the CIK link      : %6d\n", sum(screen$traded_equity)))
cat(sprintf("  kept via the name match too: %6d (of which %d ONLY by name)\n",
            sum(screen$name_equity), sum(screen$name_equity & !screen$traded_equity)))
cat(sprintf("  main_entity TRUE overall   : %6d (%.1f%%)\n",
            sum(screen$main_entity), 100 * mean(screen$main_entity)))

cat("\n--- sample groups (main_entity is NOT the extraction gate) ---\n")
print(as.data.frame(screen |> count(sample_group, name = "filers") |>
                      arrange(desc(filers))), row.names = FALSE)
cat(sprintf("\n  in_extract_scope (worth transcribing): %6d filers\n",
            sum(screen$in_extract_scope)))
cat("  Use main_entity, NOT in_extract_scope, for anything needing a share\n")
cat("  price: the debt-only filers have no stock and would drop the sample\n")
cat("  silently if they reached a returns test.\n")

cat("\n--- bands flagged but NOT kept (Matt has not ruled on these) ---\n")
cat(sprintf("  closed-end funds           : %6d filers would be added\n",
            sum(screen$would_add_cef)))
cat(sprintf("  ADRs                       : %6d filers would be added\n",
            sum(screen$would_add_adr)))
cat(sprintf("  traded partnerships (units): %6d filers would be added\n",
            sum(screen$would_add_unit)))
cat("  To include one, filter on main_entity | would_add_<band>. No re-pull.\n")
cat("\nA CIK absent from this table has no Compustat record AND no name match.\n")
cat("That is mostly trusts, funds, operating partnerships and subsidiaries, but\n")
cat("it is not proof: treat absence as 'drop by default, checkable', not as a\n")
cat("verified finding.\n")
cat("\nwrote ", SD, "/001b-entity-screen/entity_screen.parquet\n", sep = "")
