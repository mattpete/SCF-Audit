# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Start here if you are new to this project

**Collaborators:** Matt Peterson (lead) and Andrew Clark (PhD student, joined Oct 2026).

**What this is.** An archaeology of the Statement of Cash Flows. For every 10-K/10-Q since 2009 we reconstruct the SCF *as originally filed*, compare it against the same period *as re-presented in later filings*, strip out changes the FASB required, and ask whether anything left over was ever disclosed. It turns out most of it was not.

**State of play (Oct 2026).** The pipeline is built and has been run on the full population: 13,961 filers, 339,054 filings, 21.1M SCF line rows. The headline result exists — **80% of unexplained SCF revisions are silent** (no amendment, no Audit Analytics record). What is NOT done is validation: see the checklist below, where item 1 is the only thing that could invalidate the result rather than merely refine it.

**You cannot run anything until two data paths exist.** The repo holds code only; all data lives outside it and none of it is committed.

1. Create `.Renviron` at the repo root (gitignored, machine-specific). **One required line:**
   ```
   DATA_PATH = "C:/Users/<you>/OneDrive - The University of Alabama/SCF Audit/Data/"
   ```
   The trailing slash matters — the scripts paste paths together directly.

   Everything lives under that one folder, including the raw SEC files in a subfolder:
   ```
   {DATA_PATH}
       restatement-data-*.xlsx, adjustment-data-*.xlsx    licensed inputs
       scf_*.parquet, audit_sample_*.csv                  pipeline outputs
       scf_lines_parts/                                   extract checkpoint (85 files)
       comp_*.parquet, crsp_*.parquet                     for the eventual sample
       XBRL/XBRL Extracted Data/                          259 SEC parquet files
   ```
   The scripts reference the subfolder inline, e.g.
   `glue("{data_path}XBRL/XBRL Extracted Data/{yr}_{pd}_num.parquet")`, so there is no
   second path variable to set.

   Two optional vars exist only for staging data, not for running the pipeline:
   `DROPBOX_PATH` and `XBRL_DATA_PATH` are the *old* locations, read by
   `old-code/tools/sync-to-onedrive.R`. Andrew does not need either.

2. `{DATA_PATH}XBRL/XBRL Extracted Data/` holds the SEC **Financial Statement Data Sets** — 86 periods from 2009 Q1 to 2023 M12 (quarterly through 2020 Q3, monthly after), as `{period}_num.parquet`, `{period}_pre.parquet` and `{period}_sub.parquet`, 9.2 GB. The 80 GB of `.tsv` originals and the `*_tag.parquet` files are **not** staged: the pipeline reads only these three parquet patterns. `cal.parquet` also sits there — one orphan quarter of the per-filing calculation linkbase, kept for the nesting fix described under Phase 1 design.

3. `DATA_PATH` needs two **licensed Audit Analytics** exports, which must come from Matt (not redistributable): `restatement-data-031425.xlsx` and `adjustment-data-021626.xlsx`. It is also where every pipeline output is written.

   `GAAP_Taxonomy.xlsx` lives there too but **no live script reads it any more** — only `legacy/process-GAAP-taxonomy.R` does.

**Reading order.** Data pipeline lineage (what runs in what order) → Phase 1 detection design (the hard part, and why each rule exists) → Phase 2 design → Audit Analytics link → Current status → Validation checklist.

**The one rule that will save you time.** Nearly every non-obvious rule in `001a` and `001b` exists because a specific filing broke the obvious version, and that counter-example is named in the comment beside it. Before simplifying anything, read the cited case — the simpler approach is usually what was tried first and found wrong. The same goes for the figures in this file: they are measured, not estimated, so if your run disagrees, something changed and it is worth finding out what.


## Project overview

This is an academic accounting/finance research project (R), studying how SEC filers correct/restate the Statement of Cash Flows (SCF) and related financial statement line items (Net Income, Stockholders' Equity, Assets, Liabilities) across 10-K/10-Q filings, revisions, and amendments (10-K/A, 10-Q/A). It builds firm-period panels from SEC XBRL data and cross-references them against Audit Analytics restatement/adjustment data.

There is no application code, package, or test suite — this is a linear sequence of R data-processing scripts run interactively in RStudio (`SCF-Audit.Rproj`).

### Research question / hypothesis

The core question: do auditors and preparers scrutinize the SCF with the same rigor as the balance sheet and income statement?

The tension motivating the project: classification errors are conventionally treated as immaterial, and that's often defensible for the balance sheet or income statement, where classification doesn't change bottom-line totals. But for the SCF, classification *is* the statement's entire value proposition — moving an item between operating/investing/financing changes nothing about net income or total assets, yet it's the exact distinction users of the SCF rely on. A materiality framework built for the other two statements may therefore be the wrong lens for the SCF.

The hypothesis: there are many undisclosed SCF reclassifications, and where issues are disclosed, they're often characterized as immaterial even when they are numerically material by conventional thresholds.

This is why `001a` tracks the **disclosed** channel (10-K/A, 10-Q/A amendments) separately from the **silent** channel (a figure quietly changing in a later filing's comparative column), and why it works at the individual line-item level: a reclassification recharacterizes *where* a cash flow appears without moving the reported total, so a standard "did net income change" restatement screen misses it entirely. Akorn's Q2/Q3 2014 10-Q/A is the pattern in miniature — a formally disclosed amendment that restated several operating line items while leaving CFO exactly unchanged.

### The headline descriptive claim

The punchiest available result is at the **statement level**: what proportion of cash flow statements carry a revision that was never disclosed — the figures changed in a later filing's comparative column with no amendment, so the event never enters Audit Analytics at all. That is direct evidence of how prevalent undisclosed SCF revision is, and it is what the `correction_channel` silent-vs-disclosed split exists to support.

Note this claim is **robust to the tag-versus-line-item caveat below**, because it is binary per statement — did this SCF change, and was it disclosed? It does not require knowing how many individual line items moved.

### Measurement caveat: tags proxy for line items (OPEN — deliberately not settled)

*See also Limitations of the approach, item 4, for the sharper version of this: a tag can change while the printed statement reads word-for-word identically.*

`001a` observes changes in XBRL **tags**, which only proxy for changes in **line items**. A filer can retag the same line with a different element and nothing economic changes — `IncreaseDecreaseInDeferredRevenue` → `IncreaseDecreaseInContractWithCustomerLiability` under ASC 606, or `RepaymentsOfLongTermCapitalLeaseObligations` → `FinanceLeasePrincipalPayments` under ASC 842. The slippage runs one way: **tag-level counts overstate line-item changes.**

Scope it correctly rather than caveating everything. It affects descriptive *tag-level* counts ("N line items were revised"); it does **not** affect the section-level CFO/CFI/CFF measures that carry the actual tests, because a rename inside a section nets to zero and leaves the subtotal untouched — which the reconciliation check verifies directly. Section-level outcomes are therefore primary; tag-level detail is diagnostic (identifying *why* a section moved, so ASU-driven causes can be excluded).

**Left open on purpose.** Three routes to tightening it are preserved and need no re-extraction:
- `is_tag_substitution` already flags equal-value renames, so any tag-level count can be reported with and without them — a one-line robustness check.
- `plabel` (the filer's own line label) is carried through the extract; label similarity would separate a relabel from a genuine presentation change.
- `GAAP_Taxonomy.xlsx` (the `Elements` and `References` sheets, never yet opened) and the per-period `tag.tsv` files may carry FASB deprecation/replacement data. If so, renames of standard elements become an authoritative lookup rather than a fuzzy match, leaving only company-specific extension tags to heuristics.

## Commands

- Open `SCF-Audit.Rproj` in RStudio and run scripts by sourcing them or executing line-by-line — there is no CLI build/lint/test entrypoint.
- Required env vars, set in a local (gitignored) `.Renviron` at the repo root:
  - `DATA_PATH` — processed data folder (parquet outputs, taxonomy/restatement inputs)
  - `SEC_DATA_PATH` — the filing-text extraction work in `001-sec-filing-extraction/` only (see its README). A separate OneDrive folder, deliberately not under `DATA_PATH`, so the two measurement approaches share no storage. **No trailing slash**, and those scripts must build paths with `paste0`, not `file.path`, which strips it.
  - `SCF_WHO` — `001-sec-filing-extraction/` only. Your name in lower case (`"matt"` / `"andrew"`). Names your progress log and decides which filings are assigned to you, so two people can collect at once without writing the same file.
  - `DROPBOX_PATH`, `XBRL_DATA_PATH` — optional, and only used by `old-code/tools/sync-to-onedrive.R` to find the pre-OneDrive copies. Not needed to run the pipeline.
  - These are machine-specific (differ between personal/work computers) and never committed.
- `old-code/000-utilities-functions.R` is sourced by downstream scripts via `source("old-code/000-utilities-functions.R")` — run scripts from the repo root so this relative path resolves.
- No automated tests exist. Scripts self-validate with ad hoc `filter()`/`View()` checks against known CIKs, left in place at the bottom of each script under headers like `# Validation` or `# SCRATCH`. These are exploratory, not meant to run unattended as part of the pipeline.

## Architecture

**`old-code/` is retired — kept for safekeeping, not developed, not the approach.**
It holds the XBRL-tag pipeline the project started with. Nothing in it is being
worked on, and its script numbers have nothing to do with the live ones. Do not
reach for it, cite it as the current method, or carry its numbering into anything
new. Everything below about XBRL extraction, Audit Analytics linking and the
standards layer describes that retired track and is kept as a record of what was
measured.

**The live work is `001-sec-filing-extraction/`**, numbered `001` to `004` by big
step with its substeps lettered in run order (renumbered 2026-12-07; before that
it used `001a` to `001z`, which is what older notes and commits refer to). All of
its scripts sit in that one folder.

### Data pipeline lineage

Scripts are numbered by research goal: `001x` builds the SCF revision dataset from XBRL, `002x` links it to Audit Analytics. Letters run in execution order within a goal. `old-code/legacy/` holds superseded approaches, kept for reference and not part of any run.

**Live chain — run in this order:**

| script | does | runtime |
|---|---|---|
| `000-utilities-functions.R` | sourced by all; R options and helper functions | — |
| `001a-extract-scf-lines-and-changes.R` | extracts every SCF line from the raw SEC datasets and detects what changed between as-filed and latest presentation | ~33 min (checkpointed, resumable) |
| `001b-flag-standard-driven-changes.R` | attributes changes to the standards that required them and subtracts them, leaving an unexplained residual per section | ~2 min |
| `001c-build-filing-audit-summary.R` | collapses to one row per filing-period and writes the hand-audit samples | ~1 min |
| `002a-link-audit-analytics.R` | left-joins Audit Analytics onto the filing panel; identifies silent revisions | ~1 min |
| `002b-characterize-aa-restatements.R` | runs the link the other way: per AA event, what the SCF did and whether AA characterised it correctly | ~1 min |

Only `001a` touches the raw 6.2 GB of SEC files; everything after it reads parquet, so `001b`/`001c` can be re-run freely after any logic change.

All five live scripts are wired together: `002a` reads `001c`'s filing panel (`scf_filing_summary_full.parquet`) plus the two Audit Analytics exports, and `002b` reads that same panel plus `aa_cleaned.parquet` (which `002a` writes), so `002a` must run first. An earlier version of `002a` consumed `xbrl_all_tsv.parquet` from the now-superseded `legacy/extract-all-tags-from-XBRL-tsv.R` and ran AA-anchored; that version is in git history only.

**`old-code/legacy/`** (not run; numeric prefixes dropped because the old numbering no longer applies):
- `extract-all-tags-from-XBRL-tsv.R` (was `001c`) — the predecessor extractor; generated `xbrl_all_tsv.parquet`, which the superseded AA-anchored `002a` consumed; nothing in the live chain reads it any more.
- `process-GAAP-taxonomy.R` (was `001d`) — selected SCF tags by filtering `GAAP_Taxonomy.xlsx` presentation roles, covering the standard, deposit-based, insurance-based, securities-based, REIT and direct-method SCF variants. Superseded by `001a`, which reads the SEC `pre` file instead; kept as a fallback.

Removed in the reorganisation and recoverable from git history: the JSON/`companyfacts.zip` lineage (`001-extract-CF-tags-from-XBRL-json.R`), a stale copy of the TSV extractor, and `002 Create FS from XBRL data.R` (early exploration of the raw file structure).

### Staging data onto OneDrive (`old-code/tools/sync-to-onedrive.R`)

OneDrive is the single source of truth for data shared between collaborators. This tool copies the files the pipeline actually reads out of their two original homes (`DROPBOX_PATH` for processed data and licensed inputs, `XBRL_DATA_PATH` for the raw SEC files) into one `DATA_PATH` folder, preserving the subfolder layout above. Re-runnable, one-way, and it never deletes anything at the destination.

Staged in tiers — 366 files, 11.65 GB total, verified by size after copying:

| tier | files | size | what |
|---|---|---|---|
| `xbrl` | 259 | 9.23 GB | the SEC parquet the extract reads, plus `cal.parquet` |
| `future` | 7 | 1.48 GB | Compustat/CRSP — no current script reads these, needed for the regression sample |
| `outputs` | 11 | 0.48 GB | pipeline results and the hand-audit samples |
| `checkpoint` | 87 | 0.44 GB | `scf_lines_parts/` + done log + scope guard; saves a ~33 min re-extract |
| `required` | 2 | 0.01 GB | the Audit Analytics exports — the only files here that cannot be regenerated |

`DRY_RUN` defaults to `TRUE`: it prints the plan with byte counts and stops. Set it to `FALSE` to transfer. Files already present with a matching size are skipped, so re-running after regenerating outputs is cheap. Comparison is by **size, not mtime**, because cloud sync rewrites timestamps and would cause endless re-copies.

Deliberately excluded: the 80 GB of `.tsv` originals (keep them on the external drive as the archive), `*_tag.parquet` (2.4 GB, unread), and the other folders under `D:/XBRL` — `companyfacts.zip`, the per-CIK outputs of deleted scripts, the duckdb files — none of which are referenced anywhere in the repo.

**Provenance:** the extracted parquet files were produced from SEC zip downloads by a script in a different project of Matt's, not in this repo. If the panel ever needs extending past 2023 M12, that download-and-unzip step has to come along too; worth moving into `old-code/tools/` at that point so the chain from SEC zip → tsv → parquet → `001a` is documented in one place.

A publish-to-Dropbox counterpart was designed but **deliberately not built** — pending whether the external coauthor (Ryan Robinson) needs data access at all. If he does, note that `scf_filing_with_aa` and `aa_cleaned` carry Audit Analytics–derived columns, so licensing needs checking before anything AA-derived goes into a shared folder.

### Phase 1 detection design (`001a`)

Detects changes between the SCF **as originally filed** and the SCF **as later re-presented as a prior-period comparative**, at the individual line-item level. Key design decisions, each of which fixes a specific failure mode found while validating against Walmart:

- **SCF membership comes from `pre` (`stmt == "CF"`), not the GAAP taxonomy.** Taxonomy-role filtering (what `legacy/process-GAAP-taxonomy.R` does) silently drops tags a filer borrowed from another statement's taxonomy section. This is the source of the `"missing?"` entries in `Examples.xlsx` — both resolve to standard `us-gaap` tags (`RepaymentsOfLongTermCapitalLeaseObligations`, `OtherNoncashIncomeExpense`) that `legacy/process-GAAP-taxonomy.R` misses.
- **Section assignment** is derived per filing from presentation order: a subtotal closes its own section, so each line takes the first subtotal at or after it. **No canonical operating → investing → financing order is assumed**, and whatever anchors exist are used. An earlier version demanded all three subtotals in strict sequence and set `section = NA` for every line of any filing that failed — discarding 37,465 filings (11.05%) for three unrelated reasons: a subtotal merely absent (25,481 tag operating + financing but no investing), financing legitimately presented *before* investing (2,083), and 867 that satisfied the order yet were rejected because `max(line)` picked up a twice-presented subtotal. What a missing anchor really costs is certainty about the boundary it would have drawn, so those filings are now assigned **and** flagged `section_ambiguous` (34,277 filings, 10.1%) rather than silently dropped. `section = NA` no longer occurs.
- **Anchored on three specific filings**, not aggregated across comparatives:
  - `orig_*` — earliest regular 10-K/10-Q presenting the period as its own current period ("as filed").
  - `comp_*` — the **last** regular filing to re-present it as a prior-period comparative. The **silent** channel: the number changes with no amendment and often no disclosure. Last is used per the project convention that it is the final attestation of correct presentation.
  - `amend_*` — the last 10-K/A or 10-Q/A restating the period as its own current period. The **disclosed** channel. Amendments restate their *own* period, so the restated figures sit in the /A filing's current-period column, not a comparative column.

  A period is kept if it has **either** channel, so amendment-only periods are not lost. Each channel's difference is computed on its own pairwise-normalised basis; channel columns are `NA` where that channel does not exist, which distinguishes "no amendment was filed" from "an amendment changed nothing". `correction_channel` on the period summary classifies each period as Both / Amendment (disclosed) / Comparative revision (silent) / None.
- **Sign convention — resolved per line, not per filing.** Filers churn the stored sign and the `negating` display flag *in opposite directions*, so neither stored nor displayed values work alone:
  - Walmart Q3 FY2019 stores `PaymentsToAcquirePropertyPlantAndEquipment` as 7,014 with `negating = 0` (displaying an outflow as positive); the next year keeps the identical stored 7,014 and corrects the flag to 1. Same fact, different display — comparing *displayed* values invents a 14,028 swing.
  - Akorn stores `NoncashGainOnBargainPurchase` as −849 with `negating = 0`; the later filing stores +849 with `negating = 1`. Both display −849 — comparing *stored* values invents a 1,698 swing.

  Rule: if the stored value is identical the fact did not change, so adopt the later filing's presentation for both sides; otherwise use each filing's own displayed value. Genuine sign corrections still surface (Akorn's Q3 2011 10-Q tags `IncreaseDecreaseInAccruedLiabilities` as −1,024 where its own subtotal requires +1,024 — the section misfoots by exactly 2 × 1,024 — and the later filing corrects it).
- **Restrict each filing to the periods its CF statement actually presents.** `pre` maps a tag to a statement but carries no period, so joining `pre` to `num` on `(adsh, tag)` alone attaches every duration of that tag to the SCF. A Q3 10-Q reports `ProfitLoss` at `qtrs = 1` for the income statement's three-month column while its SCF is nine-month — without this filter that stray row makes the Q3 filing look like it re-presents the prior Q1 cash flow statement. The `(ddate, qtrs)` pairs at which section subtotals appear define the real SCF periods.
- **Income build-up collapse — conditional, decided by the filing's own arithmetic.** The top of the operating section is *sometimes* a nested build-up (net income → discontinued ops → income from continuing operations) where only the last line feeds the subtotal; collapsing it to one `[Income starting point]` line prevents double counting and stops a filer simplifying the build-up from manufacturing a false change (Walmart FY2016). But it is **not always nested**: Akorn presents net income *and* a discontinued-ops adjustment as two genuine parallel components with no "continuing operations" line, and its section foots only when both are counted — collapsing unconditionally discarded net income and blew a 21,461 hole in the reconciliation. So the collapse is applied only where a section does *not* foot with every line counted but *does* foot once collapsed, and is applied to both sides together if either needs it.
- **Zero-value adds/drops are not changes** — `difference` is tested before presence.
- **Tag substitution** (a line relabelled to a different element at the same amount) is flagged, not counted as an economic change.
- The **GAAP taxonomy's** Calculation sheet (in `GAAP_Taxonomy.xlsx`) was evaluated and rejected for identifying aggregates: it describes the *standard* hierarchy, not the filer's, and mislabels ordinary leaf lines (e.g. `IncreaseDecreaseInAccruedLiabilities`) as aggregates.
- **CORRECTION, and a real opportunity.** Earlier notes (and the comment block in `001a` Section 3) claim the SEC Financial Statement Data Sets "do not publish" filer calculation relationships. **That is wrong.** The datasets include a per-period `cal` file giving each filing's own calculation linkbase — `adsh`, `ptag` (parent), `ctag` (child), `negative` (sign) — which is exactly the authoritative parent/child structure the conditional income-block collapse currently infers heuristically from whether a section foots. Only one orphan quarter of it is downloaded locally (`cal.parquet` / `cal.tsv` with no period prefix, 3,601 filings, period ending 2023-03-31). Downloading `cal` for all 86 periods would let nested subtotals be resolved from the filer's own arithmetic instead of a heuristic, and is probably the highest-value single improvement available to `001a`.

**Reconciliation is the coverage test**, per the project's own logic: within a section, component differences must sum to the subtotal difference. It is only a fair test when both filings' own statements foot **and** the section boundaries are unambiguous — `recon_testable = both_sides_foot & !section_ambiguous` is that gate. Note `section_foots()` drops rows whose section is `other`/`NA`, so a side contributing no rows for a section yields no footing row at all; unknown footing must therefore default to **FALSE**. Defaulting it to TRUE (as an earlier version did) declared sections fair tests when footing was never established and inflated the pass denominator — the visible symptom was sections whose subtotal moved while not one component changed (Ryder FY2018 investing: the original supplied components via the comparative's section label but no subtotal of its own, so the subtotal read as a $2.8bn "Added" from zero). Where they foot and reconciliation still fails, the script is missing a line; where they don't, the filing's own XBRL is defective — itself a finding. A confirmed example: Walmart's Q2 FY2019 10-Q omits `ProceedsFromIssuanceOfLongTermDebt` (15,851M) from its tagged SCF entirely — the value exists in `num` but `pre` assigns it to a note, not `stmt == "CF"`, and the statement jumps from short-term debt straight to repayments.

**Validation status (Walmart + Akorn, 86 company-periods, 258 sections):**
- Reproduces every line item and amount in `Examples.xlsx` for Walmart FY2012–FY2016, all 15 section-periods reconciling exactly.
- **Where both filings' own statements foot, reconciliation succeeds 239/239 (100%).** All 8 failures are confined to sections where at least one filing's own SCF does not foot.
- Akorn FY2014 (a known restatement, Audit Analytics `restatement_key` 48887) is detected at tag level: `ExcessTaxBenefitFromShareBasedCompensationOperatingActivities` −38,710 → −29,517 against `...FinancingActivities` +38,710 → +29,517 — i.e. the script names the share-based-comp excess tax benefit line as the driver, which is exactly the discrimination Phase 2 needs and which section subtotals alone cannot provide.

**Amendment-channel checks (the two channels behave as theory predicts):**
- Akorn Q1 2012: the 10-Q/A restated CFO 6,571 → 3,049 and CFI −64,046 → −60,610, and the later comparative carries *exactly* those figures. The disclosed and silent channels agree, which is the expected consistency check.
- Akorn Q2 and Q3 2014: the 10-Q/A restated four and three operating **line items** while leaving CFO **unchanged** (the line changes net to zero) — a disclosed correction that is purely a within-operating reclassification. This is precisely the pattern the project hypothesises: classification treated as immaterial. Note the later comparatives then moved the subtotals *further*, so amendment and comparative disagree for these periods.
- Walmart Q2 FY2014 has a 10-Q/A that did not touch the cash flow statement at all (`n_amend_lines_changed == 0`), so it is correctly classified as a silent comparative revision rather than a disclosed one.

**Outputs** — four grains, each a rollup of the one before. Join keys are `cik` + `start` + `end`, plus `tag` or `section`:

| output | grain | notes |
|---|---|---|
| `scf_lines_parts/` (**directory**) | filing × SCF line × period | every filing's rendition, uncompared. Includes `sic`/`afs` for sample screening. Read with `arrow::open_dataset()`, **not** `read_parquet()` |
| `scf_line_changes.parquet` | company-period × tag | the main deliverable. `orig_val`; `comp_val`/`difference`/`change_type` (silent channel); `amend_val`/`amend_difference`/`amend_change_type` (disclosed channel); plus `is_tag_substitution`, `negating_changed`, `stored_value_same` |
| `scf_section_changes.parquet` | company-period × section | `subtotal_difference` vs `component_difference`, `recon_diff`, `recon_ok`, `both_sides_foot` |
| `scf_period_summary.parquet` | company-period | `cfo/cfi/cff_difference`, `net_difference`, `period_type`, `correction_channel`, `sic`, `afs` — the table to regress on or merge to Audit Analytics |

`difference = orig_val − comp_val` (as-filed minus subsequent, matching `Examples.xlsx`).

Practical path: filter `scf_period_summary` for interesting periods → drop to `scf_line_changes` to see which tags drove it (what Phase 2 needs) → `scf_lines_parts/` to inspect a filing as filed.

### Phase 2 design (`001b-flag-standard-driven-changes.R`)

Attributes changed SCF line items to the standards that required them, sums what each standard accounts for within a section, and subtracts it:

```
unexplained_difference = subtotal_difference - standard_applied
```

Each of the five standards in the `STANDARDS` reference table carries an inline comment block: what it changed, its SCF impact, the nominal effective date, the window observed in our data, and the measured section-level impact. Attribution records **which standard and what kind of impact**, not one boolean, because the standards threaten different outcome variables (see the measured table under Phase 2 in the roadmap). **ASU 2016-15 is deliberately absent** — the detector found no wave in any of its tags, so including it on theory alone would delete genuine revisions.

Three constraints the data forced, each after a failed attempt — do not undo them without re-reading the cited case:

1. **Patterns must match BOTH sides of a rename.** Matching only the new tag leaves the offsetting old-tag change unattributed, so the pair stops netting to zero and subtracting manufactures a residual in a section that never moved. This is why ASU 2016-01 matches `AvailableForSaleSecurities` rather than only the `Debt`/`Equity` variants, and why ASC 606 lists `DeferredRevenue` alongside the contract-liability tags. The cost is breadth, traded against narrow windows.
2. **The adjustment may only explain movement away, never create it.** A plain `subtotal - standard` pushed 12,592 periods from "intra-section reclass" to "net cash flow change" — backwards. The attributed amount is applied only in the direction of the observed movement and capped at its size (`std_applied`). Four sanity checks in the script assert this: zero residuals exceeding the original move, zero sign flips, zero flat sections made to move, and the raw decomposition `standard + other = subtotal` exact on all reconciling sections.
3. **Windows must be tight, and a disclosed correction overrides attribution.** With a window starting FY2014, **Akorn FY2014** (`restatement_key` 48887 — a documented restatement) came back "explained by standard" with a zero residual: a real misstatement erased by a standard not yet issued. Windows are now bounded by the issuance date *and* the three-year comparative reach of a 10-K (an FY2017 adopter can restate FY2015–16, not FY2014), and **any period with a disclosed amendment is never attributed to a standard** — independent evidence of a real error wins. Akorn FY2014 now reads "unexplained (candidate revision)" across all three sections.

**Result on the full population:** of 52,233 testable sections that moved, standards explain all of the movement in ~12% and part of it in ~8%; **42,160 sections remain unexplained candidate revisions.** Financing/investing are ~14.5% explained, operating ~10% — consistent with 606/842 being intra-section renames.

**Known limits.** ASC 842's `"Lease"` pattern is the most over-inclusive entry (3,163 tags) and relies on its narrow window; tighten it first if a residual looks suspiciously small. More generally, tag × window attribution will always produce false positives — Akorn is the proof, and the amendment override only catches cases the filer disclosed. Report headline numbers **both with and without** the ASU exclusion rather than treating the adjusted figure as truth.

**Outputs:** `scf_line_changes_flagged{suffix}.parquet` (line rows + `standard`, `source`, `impact`, `is_standard_driven`, `standard_overridden`, `era`), `scf_section_adjusted{suffix}.parquet` (+ `std_difference`, `std_applied`, `unexplained_difference`, `section_verdict`), `scf_period_adjusted{suffix}.parquet` (+ `cfo/cfi/cff_unexplained`, `period_type_adjusted`, `standards_involved`, `era`). `IN_SUFFIX` at the top selects which `001a` build to read (`"_full"` or `""`).

**Era flags** (on the period output) mark periods that are not clean evidence: 17.6% are `early XBRL phase-in` (FY≤2012), 7.1% `censored right edge` (FY≥2022, where the panel simply lacks later filings to serve as comparatives), leaving 75.3% `clean`. Whether to exclude the early-XBRL era is still an open decision; it is flagged separately from FASB-driven changes on purpose.

### Hand-audit summary (`001c-build-filing-audit-summary.R`)

Collapses the pipeline to **one row per filing-period** (267,282 rows × 61 cols) so a case can be checked against the actual SEC filing by hand. Carries company name, fiscal year/period, both anchor filing dates and accession numbers, **EDGAR index URLs** for the original/comparative/amendment filings, the three section totals as filed and as latest presented, the change, the standard-driven portion, the unexplained residual, per-section changed flags and tag counts, and a readable string of every changed tag with its before/after amounts and standard attribution.

Grain note: one row per filing 99% of the time — 264,477 distinct filings produce 267,282 periods, because 2,769 filings anchor 2–3 periods (typically a 10-K covering both its annual period and a Q4). `n_periods_this_filing` flags those so they are not mistaken for duplicates.

Company name and `fp` do **not** survive `001a` (which carries only `cik`/`sic`/`afs`), so `001c` rebuilds them from the raw `sub` files.

All amounts are RAW DOLLARS as tagged, so they tie to a filing without rescaling; only the `*_changed_tags` strings use $ thousands for readability.

**It also writes two ready-made audit samples** (`audit_sample_changed.csv`, `audit_sample_unchanged.csv`; n = 120 each, fixed seed), drawn only from testable, clean-era periods — a case that fails the pipeline's own quality gates is not a fair test of whether the summary is accurate. Pool: 120,985 periods (15,874 changed / 105,111 unchanged). Population split overall: **83.3% of filing-periods show no section change, 16.7% do**; of the changed ones, 3,337 are fully explained by a standard and 41,174 retain an unexplained residual.

Worked examples from the sample, showing the kind of thing an audit should confirm:
- *Weis Markets FY2016* — `Depreciation` (66,496) and `AmortizationOfIntangibleAssets` (10,366) both go to zero while `DepreciationDepletionAndAmortization` appears at 76,862, i.e. exactly their sum: a 2-into-1 tag consolidation netting to zero. CFO still moves 2,517, correctly traced to a different line (receivables/prepaid).
- *SunCoke Energy Partners Q1 2017* — CFI moves 100, sole changed tag `IncreaseDecreaseInRestrictedCash`, correctly attributed to ASU 2016-18 and leaving no residual.

### Audit Analytics link (`002a-link-audit-analytics.R`)

The XBRL filing panel is the **main table**; Audit Analytics is **left-joined** onto it. That orientation is the point: AA only records a restatement once a filer *discloses* it, so a period where the pipeline finds an unexplained SCF revision and AA has nothing is a **silent revision** — invisible to any study that samples from AA. An earlier AA-anchored version of this script (see git history) could only measure how much of AA we match, and by construction could not see the silent population at all. The AA-anchored view survives as a coverage diagnostic only.

**Join key:** `cik` (10-digit padded) plus the filing's `period_end` falling inside AA's restated/adjustment window. AA windows are firm-level date ranges spanning several reporting periods, so one AA event legitimately matches several filing-periods and a period can match several events; matches are aggregated to one row per filing-period.

**Two independent disclosure channels**, kept separate because a filer can use one without the other: an **amendment** (10-K/A, 10-Q/A) that actually changed the SCF, detected by `001a` from the filings themselves; and an **AA record** covering the period. AA records are further split by `aa_flagged_cash_flow` — AA can log a restatement for, say, revenue recognition that happens to move the SCF too, so the event is disclosed but its cash-flow nature was never identified.

**No right-censoring on the AA side:** AA disclosure dates run to 2025-03 (restatements) and 2026-02 (adjustments) while the panel stops at 2023, so even a 2023 revision had time to be disclosed. The panel's own right edge is a separate problem — see the `era` flag.

**Headline result** (clean sample: testable sections, clean era, n = 120,985 filing-periods; 13,409 carry an unexplained revision):

| | n | share of revisions |
|---|---|---|
| **SILENT — no AA record, no amendment** | **10,727** | **80.0%** |
| In AA at all | 2,569 | 19.2% |
| AA flagged it as a cash-flow failure | 842 | 6.3% |
| Amendment but no AA record | 113 | 0.8% |

So four in five unexplained SCF revisions never surface in either disclosure channel, and only about one in sixteen is characterised by AA as a cash flow problem.

**It is not a small-filer artifact.** The silent rate is essentially flat across filer status — 82.1% for large accelerated filers, 78.2% accelerated, 74.0% non-accelerated, 83.4% smaller reporting. Large accelerated filers are, if anything, *slightly more* likely to have a silent revision, which rules out the obvious objection that this is micro-cap tagging sloppiness.

AA catches cross-section reclassifications marginally more often than net-cash-flow changes (21.0% vs 17.6% in AA), and characterises them as cash-flow issues more often (531 of 6,210 vs 311 of 7,199) — but both rates are low.

**Reverse coverage diagnostic:** of 14,029 AA events whose window overlaps the panel, 9,136 (65.1%) match at least one filing-period. The 35% gap is expected — AA covers filers and periods the XBRL panel does not.

**Outputs:** `scf_filing_with_aa{suffix}.parquet` (the filing panel plus `aa_match`, `aa_flagged_cash_flow`, `aa_n_events`, `aa_first_disclosed`, `aa_days_after_filing`, `aa_keys`, `disclosure_status`, `silent_revision`, `aa_missed_cash_flow_nature`, `in_clean_sample`) and `aa_cleaned.parquet` (17,703 deduplicated AA events: 14,037 restatements, 3,666 adjustments, 1,772 cash-flow flagged, 5,062 formal 8-K Item 4.02).

### AA restatement characterisation (`002b-characterize-aa-restatements.R`)

`002a` and `002b` are deliberately opposite and neither replaces the other:

| | unit | question |
|---|---|---|
| `002a` | our filing-period | of **our** revisions, how many did AA never record? (**silence**) |
| `002b` | the AA event | of **AA's** restatements, what did the SCF do, and did AA characterise it correctly? (**accuracy**) |

`002b` is silent on the silent population by construction — AA only exists where a filer disclosed. It is the accuracy check on the disclosed channel, not a prevalence estimate.

**The two hard parts are both grain mismatches, and the fixes are not interchangeable.**

1. **One AA record spans many of our periods.** AA windows are firm-level date ranges: median 364 days, one quarter at the 25th percentile, over five years at the 99th. They are *fiscal-period aligned* (begins cluster in months 1/4/7/10, ends in 3/6/9/12), so a window maps onto a set of reporting periods rather than cutting across them. Each event is expanded to the periods it covers, characterised, and rolled back up.

2. **Our figures are YTD, so they nest and must never be summed.** Within one fiscal year the panel holds Q1 (3 months), Q2 (6), Q3 (9) and FY (12) — roughly 67k periods at each length. Q3 *contains* Q1. Summing the four counts the same dollars up to four times. Fix: within each (cik, fiscal year) keep the **single longest period the window covers** — the "annual basis" — which is one non-overlapping observation per fiscal year, and only then sum across years. If a window ends in June the 12-month period is not covered and the 6-month Q2 YTD is correctly chosen instead. So `n_fy_covered` counts **fiscal years, not filings**: a 3-year event has 3 rows, not 12.

   YTD figures are deliberately **not** differenced into discrete quarters. It is arithmetically possible (Q3 − Q2) but every differenced quarter inherits the error of two filings, and a window aligned to quarter ends gains nothing from it.

**A "strict containment" rule was built, measured and rejected — do not reinstate it.** Also requiring `period_start >= misstate_begin` looks like it removes contaminated figures but does not: a YTD period *always* starts at the fiscal year start, so the condition only asks whether the AA window happens to open on a fiscal year boundary. For a window opening in April, every YTD period of that year starts in January, so the whole year is discarded although the window covers Q2–Q4. Measured cost: 12,971 annual rows fall to 4,802 (−63%), and 4,112 of 17,703 windows open mid-year. It selects on window alignment, not data quality. The genuine limitation — with YTD data you cannot isolate Apr–Jun without differencing — is carried as a flag (`fy_fully_in_window`, `n_fy_fully_covered`) and a sensitivity cut instead. That cut shows fully covered years change *more* often, not less (39.8% vs 34.5%), so mid-year openings are not driving the result.

**Three further decisions the data forced:**

- **The event verdict is a severity rank, not a sum.** Signed changes summed across years let offsetting years cancel: CFO +500k in FY2014 and −500k in FY2015 sums to zero and would read as "no change" although both years moved. The verdict is the most severe per-year verdict (net change > cross-section > intra-section > none); dollar sums are carried separately as magnitudes only, alongside `abs_section_change`, which survives cancellation.
- **The verdict uses the RAW taxonomy, not the standards-adjusted one.** An AA record *is* a disclosed correction, and `001b`'s own rule is that a disclosed correction beats standard attribution — subtracting a standard here would erase the very event AA recorded. `scf_verdict_adjusted` is kept beside it so the effect is visible; the two agree on ~95% of events.
- **Detection is LINE-level, derived from the verdict.** `001c`'s `any_change` is TRUE only when a section *subtotal* moved, so building detection on it is blind to within-section reclassification — exactly the phenomenon the paper is about. `scf_detected` is therefore `scf_verdict != "No change"`, and `scf_section_moved` is kept separately. The difference is not cosmetic: detection on AA's cash-flow-flagged events reads **70% section-level but 95.3% line-level**.

**Headline results (9,183 of 17,703 AA events match the panel; 65.6% of those whose window ends inside the panel era, reconciling with `002a`'s 65.1%):**

**Most AA restatements have nothing to do with the cash flow statement, and the reporting is built around that.** AA's GAAP failures field is a pipe-delimited list of labels, exactly one of which names this statement — `"Cash flow statement (SFAS 95) classification errors"`, carried as `cfr`. It appears on **1,772 of 17,703 events (10%)**. The rest are debt and warrant issues (3,829), tax (2,402), revenue recognition (2,054), accruals, expense recording and so on.

So pooling every AA event and reporting what the SCF did is **not** a statement about cash flow restatements — it mostly measures background tagging churn, because ~78% of all panel periods show some line-level change with no restatement involved. The primary population is therefore `cfr == 1`; everything else is a **control group**.

*What the SCF did, conditioned on AA's own label (matched events: 992 cash-flow, 8,191 other):*

| verdict | AA named cash flow | AA named something else |
|---|---|---|
| **Cross-section reclass** | **40.4%** | 10.3% |
| Net cash flow change | 29.7% | 23.4% |
| Intra-section reclass | 25.1% | 51.8% |
| No change | 4.7% | 14.5% |

**Cross-section reclassification is the discriminating category** — cash moving between operating/investing/financing is what a cash-flow classification error actually looks like — and it is **3.9x commoner** where AA named the cash flow statement. Conversely the "lines moved, subtotals intact" pattern is *more* common in the control group (53.3% vs 25.4%), which is what ordinary tagging churn looks like. An earlier draft of this section pooled the two groups and reported "48.9% intra-section" as a headline; that figure was the control group and has been removed.

*The base rate, which is what makes any of this interpretable:*

| basis | n | line changed | **section changed** |
|---|---|---|---|
| all panel filing-periods | 267,282 | 77.9% | **16.7%** |
| fiscal years inside any AA window | 12,971 | 86.1% | **34.5%** |
| fiscal years in an AA window, *other* failure only | 11,383 | 85.0% | **30.2%** |
| fiscal years in an AA *cash-flow-flagged* window | 1,588 | 94.1% | **65.6%** |

**The strongest validation evidence in the project, and it needs no hand-auditing.** AA's `cfr` flag is coded by human analysts reading disclosures; our section-change flag is XBRL arithmetic. Fully independent, and the section-level rate runs 16.7% baseline → 30.2% (other failures) → **65.6%** (cash-flow failures), a 3.9x lift. Note the control group also shows lift (1.8x), which is expected since a restatement of any kind often touches the SCF.

**Ranked across all 32 AA failure labels with 100+ fiscal years, the cash flow label sits at #1** (65.6% section-change rate). The bottom of that table is debt/equity classification (20.0%) and debt/warrants (23.7%), barely above the 16.7% baseline. Our arithmetic independently reproduces AA's human coding *in rank order*, which is a sharper test than any single rate. The script prints the full table; if the cash flow label ever stops ranking at or near the top, the detection logic has broken.

This also settles a design question empirically: the line-level measure is near saturation at baseline (77.9%) and barely discriminates, while the section-level measure separates cleanly — independent support for treating **section-level outcomes as primary and tag-level as diagnostic**.

*Detection on AA's cash-flow events:* **95.3%** of the 992 show line-level movement and 70.0% move a subtotal. Only **47 events (4.7%)** show nothing — the candidate false-negative pool for the whole detection design, now small enough to read exhaustively.

*The under-characterisation claim, stated so it survives the obvious objection.* Among AA events that named some other failure, **2,650 moved a section subtotal** (2,636 of them cross-section or net-change), median absolute move $5.0M and p90 $394M. AA recorded these restatements and never characterised them as cash flow problems. The claim rests on the 30.2% vs 16.7% lift, not on the raw count: some of that movement is baseline churn, and the line-level version of this cell (7,003 events) should not be quoted because most of it is within-section churn AA could reasonably decline to call a cash-flow failure.

**A real defect this surfaced in `001b`, not yet fixed.** `001b`'s rule that "a disclosed correction is never attributed to a standard" keys on **amendments only** — it runs before the AA link exists, so AA-disclosed periods were never protected. Measured exposure: the standards layer fully claimed 139 of 4,473 changed AA-matched fiscal years (**3.1%**). Small, but it is the Akorn failure mode arriving through the AA channel, and the fix is to feed AA matches back into `001b`'s override.

**Other findings:** formal 8-K Item 4.02 restatements — the most serious tier — are *more* likely to show no SCF change (20.2% vs 13.4% overall), consistent with the worst restatements being income/balance-sheet issues. AA's reported cumulative change in net income correlates only modestly with the size of our section move (Spearman 0.357), as expected when SCF classification errors need not touch net income. Event-level detection rises with window length (83.9% → 97.1%), which is mechanical — longer windows cover more fiscal years — so `pct_fy_changed` (27.2% → 42.0%) is the comparable figure.

**Outputs:** `aa_events_scf_characterised.parquet` (one row per AA event, all 17,703 retained including unmatched, with `matched_panel`, `no_match_reason`, `scf_verdict`, `scf_verdict_adjusted`, `scf_detected`, `scf_section_moved`, per-section change sums, `abs_section_change`, `aa_vs_us`) and `aa_event_periods.parquet` (the event x fiscal-year annual basis). Two targeted hand-validation samples are written to `aa_validate_cf_flagged_no_change.csv` (n = 47, our candidate false negatives) and `aa_validate_section_moved_not_flagged.csv` (n = 60, AA's candidate under-characterisations) — drawn from the disagreeing cells, because the agreeing cells settle nothing.

### Running `001a` (config at the top of the script)

The script has two phases with **separate scopes**, which is the single most important thing to understand before running it:

| config | controls | recommended |
|---|---|---|
| `TARGET_CIKS` | **extraction** — which CIKs get pulled from the raw files into the parts directory | `NULL` (everything) |
| `ANALYSIS_CIKS` | **analysis** — which extracted CIKs get compared | subset freely |
| `PILOT_N_CIKS` | random sample of N filers at extraction (unions with `TARGET_CIKS`) | `NULL` |
| `RESUME` | `TRUE` continues an interrupted extract; `FALSE` wipes the parts and starts clean | `TRUE` |

**Why extraction should always be full.** Filtering by CIK saves almost nothing: extraction is I/O-bound on *reading* each period file, not on processing rows. Measured on `2019_Q1`, two CIKs took 5.3s and all 5,211 filings took 6.2s — 2,600× the filings for 17% more time. A full extract is roughly **10–15 minutes**, so building a partial one only means being unable to reuse it for a different sample later. Extract once; subset at analysis.

**Two phases, with the expensive one checkpointed.** Extraction (Section 5) writes one parquet part per period to `{DATA_PATH}scf_lines_parts/` and appends to a done-log at `scf_lines_parts_done.csv`; analysis (Sections 6–10) reads only the lines belonging to anchor filings. The analysis is cheap (~3s for two companies) and rerunnable, so detection logic can be tuned, and pilots or memory-bounded CIK chunks can be run, without ever re-extracting.

**Changing `TARGET_CIKS` requires `RESUME <- FALSE` once.** The scope guard refuses to resume into parts built for a different extraction scope; that reset rebuilds the full parts directory in the same run.

**Checkpointing is per PERIOD, not per CIK** — the SEC Financial Statement Data Sets are organised by period (one `num`/`pre`/`sub` file holds every filer for a quarter), so resuming per CIK would mean rescanning all 86 period files (6.2 GB) per company. The JSON lineage in `001`/`001b` can checkpoint per CIK only because `companyfacts.zip` stores one file per company.

Three things make resume safe:
- A period is logged as done **even when it yields zero rows** (the target CIKs may not have filed). Otherwise zero-row periods retry forever and the completeness gate never passes.
- A **scope guard** (`scf_lines_parts_scope.rds`) refuses to resume into parts built for a different `TARGET_CIKS`, which would silently mix scopes and corrupt the anchors.
- A **completeness gate** stops before the analysis if any expected period is missing, because picking the *last* filing to re-present a period is only correct on a complete extract — a partial one would silently choose the wrong comparative.

**Memory note:** `scf_lines_raw.parquet` no longer exists as a single file; read the parts with `arrow::open_dataset(lines_dir)`, not `read_parquet()`. Also, arrow memory-maps parquet on read, so having an output file open in RStudio or a VS Code R session will block the next run's write on Windows ("user-mapped section open"); `write_parquet_safely()` retries for ~30s but cannot outlast a held handle.

### Core pattern: original vs. best value

Every pipeline script (`001`, `001b`, `001c`, `legacy/process-GAAP-taxonomy.R`) repeats the same restatement-tracking pattern per tag/account:

1. **Original**: earliest regular (10-K/10-Q) filing where a given (cik, tag, period) was the *current* reporting period (`is_current_period`, computed as `ddate == period` in the TSV lineage or `end == max(end)` per filing in the JSON lineage).
2. **Comparatives**: later regular filings that report the same period as a *prior-year/quarter comparative* — these can silently restate the original number without a formal amendment.
3. **Amendments**: 10-K/A or 10-Q/A filings covering the same period, filed after the original.
4. **`best_val`**: amendment > comparative revision > original, in that priority order. `correction`/`correction_channel`/`correction_route` categorizes which of these happened (naming varies slightly by script vintage).

`legacy/process-GAAP-taxonomy.R` extends this with two extra states other scripts don't have:
- **Sign flip** detection — a same-magnitude, opposite-sign restatement, treated as a reclassification rather than a real correction.
- **Disaggregation** — a tag that appears only in later comparative filings (never in the original filing for that period) is treated as evidence the original line item was later split apart; these get synthetic rows with `correction = "Disaggregated"` and `original_val = 0`.

### Raw data quirks handled throughout

- SEC's Financial Statement Data Sets switched from quarterly to monthly releases mid-2020 (`Q1..Q3` through 2020, then `M10, M11, M12`, then `M01..M12` from 2021 on) — the `search` grid in every TSV-lineage script encodes this.
- `dimh == "0x00000000"` marks the undimensioned "parent" value for a tag; dimensioned (e.g. segment-level) rows are only used as a fallback when no parent value exists for that (adsh, tag, ddate, qtrs).
- `iprx == "0"` and `uom == "USD"` are required quality filters on the raw `num.tsv`.
- CIKs are always zero-padded to 10 digits (`str_pad(..., width = 10, pad = "0")`) to join consistently across sources (XBRL, Audit Analytics).

### Audit Analytics source data

Two licensed exports in `DATA_PATH`, read by `002a`: `restatement-data-031425.xlsx` (21,815 rows) and `adjustment-data-021626.xlsx` (3,892 rows). Both are cleaned the same way — materiality, big-4, fraud, ICMW, SEC-inquiry and cash-flow-failure indicators derived from the raw fields — then deduplicated on `(cik, file_date)` with a formal restatement outranking an adjustment, and combined into 17,703 events (`aa_cleaned.parquet`). AA's own label for the phenomenon this project studies is the string `"Cash flow statement (SFAS 95) classification errors"` inside the pipe-delimited failures field; `cfr`/`aa_flagged_cash_flow` is derived from it. 1,772 of the cleaned events carry it. See the Audit Analytics link section for the join itself.

### `old-code/000-utilities-functions.R`

A general-purpose R helper library sourced by other scripts, not specific to any one pipeline stage: variable transforms (`winsorize_x`, `truncate_x`, `standardize_x`), Fama-French 12/49 industry classification from SIC codes (`assign_FF12`, `assign_FF49`), logistic regression holdout/performance helpers built for `rsample`/`broom` workflows, LaTeX/`modelsummary` formatting helpers, and an event-study trading-day window function (`trading_day_window`). Also sets global R options (no scientific notation, `America/New_York` timezone for date handling).

## Second track: statement extraction from filing text (`001-sec-filing-extraction/`)

Started Nov 2026, parallel to everything above and **not** part of the `old-code/001`/`old-code/002`
chain. Instead of reading XBRL tags, it pulls the cleaned text of a filing off WRDS
Cloud, locates the printed statement, and reads the line items out of that block
as structured rows. Matt's reason: the XBRL data is too messy for this.

Two things it gets that the XBRL route cannot. It reaches back to **2002** rather
than 2009, which is what Audit Analytics coverage and IBES cash flow forecasts
actually need. And it sees the **printed line item**, not the tag, which is exactly
the gap recorded as limitation 4 above.

**RESOLVED 2026-11-19: it runs BESIDE the XBRL pipeline as an independent second
measurement, covering 2002-2025 on its own.** It is not stitched onto the XBRL
panel at 2009 — that would put a measurement break in the middle of the panel.
Two methods agreeing is far stronger evidence than either alone, and it is the
obvious way to settle validation item 1. Reusing `old-code/001a`'s comparison *code* is
fine and intended; merging the *data* is not.

| | |
|---|---|
| old-code | `001-sec-filing-extraction/` (at the repo root, not under `old-code/`) |
| Data | `SEC_DATA_PATH` — its own OneDrive folder, deliberately separate from `DATA_PATH` |
| Source | WRDS Cloud filing text. **No EDGAR scraping** — settled, do not revisit |
| Extra env var | `SCF_WHO` ("matt" / "andrew") — names your progress log and decides which filings are assigned to you |

**Four steps.** The number is the step, the letter is the order inside it. Run
scripts **from the repo root** so `.Renviron` loads.

| step | scripts | state |
|---|---|---|
| **001** build the filing list | `001a-build-filing-inventory.R`, `001b-build-entity-screen.R` | **built and run.** 913,756 rows, 780,364 filings to fetch, 24,065 filers |
| **002** pull the statement text | `002a`–`002c` scan, `002d` locate, `002e` export, `002f` run one wave, `002g` run waves until done | **built and run to completion.** 753,484 collected, 26,880 with no usable text. Locating hits 96.6% on a fresh holdout |
| **003** transcribe | `003a-claim-extract-batch.R`, `003b-file-extract-batch.R` (which calls `000-frame-builder.R`) | **built.** 953 statements transcribed of 481,814 located — done in harness, batch by batch |
| **004** check and requeue | `004a-footing-status.R`, `004b-entity-check.R`, `004c-stage-rescan.R` | **built and run.** 64 filings sit in the arithmetic rescan queue |
| step 5, find revisions | none yet | mostly `old-code/001a` already — map step 003's output onto its `scf_lines_parts/` shape |

`002a`–`002c` each have a `-grid` twin that runs the same scan as a 100-slice SGE
array job on the WRDS grid; `002f` picks between them. `000-frame-builder.R` and
`000-inventory-helpers.R` are libraries — sourced, or called as a subprocess,
never run by hand. The `dev-` scripts are not in the chain: the superseded anchored
locator, the holdout draw, the review export, the grid/ssh equivalence check.

**Extraction is done IN HARNESS, in batches — not through the paid Batch API.**
Matt's decision 2026-11-19. Do not propose the API route or quote its cost
unless asked.

**Two people work this at once, so nobody writes a shared file.** The inventory
is a cached join, rebuilt by re-running `001a`; progress lives in append-only
per-person logs at `001a-filing-inventory/logs/progress_{SCF_WHO}.csv`. Filings are assigned
by CIK, so a firm is never split and assignment does not reshuffle as the
inventory grows. Claim work with `inv_todo()`, record it with `inv_log()`.

Storage, measured: **18.6 GB raw, ~6 GB compressed** for 780,364 filings at 25.6
KB each. Chunk text goes in parquet partitioned by year, *not* 780k loose files —
OneDrive syncs per file and every collaborator downloads all of them.

**Read `001-sec-filing-extraction/README.md` before touching any of it.** It holds
the measured hit rates, the parameter sweeps, the traps that pass every structural
test (parent-only Schedule I statements, press-release exhibits, restatement
reconciliations), the form-list and SIC traps the inventory had to settle, and the
reason the 500-filing sample cannot be redrawn. That detail is deliberately kept
out of this file, which loads every session.

## Current status (as of 2026-10-15)

**Full population extracted and analysed, with the section-assignment fixes applied.** Run took 32.95 min end to end (extract rebuild + analysis), 14.4 GB peak on a 127 GB machine — comfortably in memory, no chunking needed.

| | |
|---|---|
| Extract | 85 parts, 13,961 CIKs, 339,054 filings, 21.1M SCF line rows |
| Company-periods with a correction channel | 267,288 (265,107 comparative, 7,740 amendment) |
| Outputs | `scf_line_changes_full.parquet` (170 MB, 8.9M rows), `scf_section_changes_full.parquet` (23 MB, 768,903), `scf_period_summary_full.parquet` (6.8 MB, 267,282) |

**Reconciliation after the fixes** — on testable sections (both sides foot, boundaries unambiguous): **600,144 pass / 3,024 fail = 99.50%**. Before the fixes the comparable figure was 14,174 failures at 2.27%. Most of that "failure" population was the `coalesce(footing, TRUE)` bug manufacturing fair tests that weren't, plus filings whose sections had been discarded wholesale. 51,398 sections (6.7%) are quarantined as `section_ambiguous`; 118,453 have a side that does not foot.

**Walmart regression still exact** — all 15 annual section-periods at `recon_diff = 0`, reproducing `Examples.xlsx`.

**Answered by the broad run:**
- `order_ok == FALSE` affected 11.05% of filings and is now fixed — `section = NA` no longer occurs at all (was 5.38% of lines); ~944k lines recovered into real sections.
- Analysis fits in memory at full scale (14.4 GB), so `ANALYSIS_CIKS` chunking is unnecessary.
- The failure gradient is filer-quality, not a mechanism: pre-fix rates ran 0.46% (large accelerated) to 5.46% (smaller reporting), a 12× spread, with over-represented tags being related-party debt, warrants and derivative liabilities. Discontinued operations was tested and **ruled out** — sections containing any discontinued-ops tag failed at 1.77%, *below* baseline.

**Phase 2 is built** (`001b`, run on the full population). After removing standard-driven amounts, 42,160 testable sections retain an unexplained movement — the candidate revisions.

**All three pieces of the headline claim now exist:** (a) detect SCF revisions (`001a`), (b) strip standard-driven ones (`001b`), (c) show the survivors are absent from Audit Analytics (`002a`). **Result: 80.0% of unexplained SCF revisions in the clean sample are silent** — no AA record and no amendment — and only 6.3% are characterised by AA as a cash-flow failure. The rate is flat across filer size, so it is not a micro-cap artifact.

**The build is done; validation is what remains.** Next steps, in priority order:

1. **Confirm silent revisions are real revisions** — see Validation checklist item 1. Nothing else matters until this holds.
2. **Sample construction**, now decidable because the numbers exist: drop financials (SIC 6000-6999) and probably utilities; decide what to do with the 20.8% non-testable and 6.6% ambiguous sections; truncate the panel to the clean era (roughly FY2013–2021, excluding early-XBRL phase-in and the censored right edge).
3. **Download the per-period `cal` files** and replace the heuristic income-block collapse with the filer's own calculation linkbase (see the CORRECTION bullet under Phase 1 design). Highest-value engineering improvement available.
4. **Feed AA matches into `001b`'s disclosed-correction override.** `001b` already refuses to attribute a period to a standard when an *amendment* disclosed a correction (the guard that rescued Akorn FY2014), but it runs before the AA link exists, so a period disclosed only through Audit Analytics gets no such protection. `002b` measures the exposure: the standards layer fully claimed **139 of 4,473 changed AA-matched fiscal years (3.1%)**. Small, but it is the Akorn failure mode arriving by a second route, and a real defect rather than a judgement call. The fix needs a dependency inversion, since `001b` would have to read `aa_cleaned.parquet` which `002a` currently writes: either move the AA cleaning into its own earlier script, or let `001b` take the AA event table as an optional input.
5. **Read the 47 AA-flagged-but-undetected events** (`aa_validate_cf_flagged_no_change.csv`) — the candidate false-negative pool for the whole detection design, now small enough to read exhaustively rather than sample.
6. **Decompose the 3,178 unmatched AA events whose CIK and era are both present** — 36% of all unmatched events, and the only part of the coverage gap that could be a join defect rather than genuine non-coverage.
7. **Measure the income-statement change from XBRL** rather than taking AA's `chg_ni`, so the two magnitudes in the disclosure-decision test are symmetric. Needs no re-extraction (net income is already present for 98.2% of periods) and routes around validation item 12. **Note what the dNI diagnosis changed about the reason:** our net income change is a different measure from AA's, not a cleaner one, so the point is to make BOTH regressors the same kind of quantity rather than to make either more accurate. Lower priority than the CFO hand-validation.
8. **The consequence tests, which are what lift this from a minimum paper to a top-tier one.** The disclosure-decision result establishes that firms treat SCF errors as immaterial; it does not establish that anyone is harmed. Candidates, in rough order of tractability: future cash flow prediction (does an unrevised CFO forecast future CFO worse?), return prediction around the revealing filing, analyst cash flow forecast errors (I/B/E/S), and covenant or credit-model settings where CFO is a direct input. Compustat/CRSP are already staged in `DATA_PATH`; I/B/E/S is not and would need acquiring.
9. **Lower priority:** the residual 3,024 testable reconciliation failures (0.5%) — a footnote rather than more engineering.

### Hand-audit in progress

`001c` writes `audit_sample_changed.csv` and `audit_sample_unchanged.csv` to `DATA_PATH` (120 cases each, seed 20260922, drawn only from testable clean-era periods). Each row carries both filings' accession numbers and **EDGAR index URLs**, the three section totals as filed and as latest presented, and a readable string of every changed tag with before/after amounts. Matt is working through these. In the *changed* sample the named tags should differ between the two linked filings; in the *unchanged* sample all three section totals should be identical in both. Disagreements are the most valuable output — they test the logic from outside.


**Housekeeping:** the 451 MB of `scf_lines_parts/` sit in Dropbox and sync to every collaborator despite being rebuildable from the raw SEC files in ~33 min — worth pointing `lines_dir` at local disk now that two people are working from it.

## Measurement validation against Audit Analytics (the dNI test)

The idea, which is the best validation this project has: net income runs through **exactly the same machinery** as CFO, and AA hand-codes the income effect of every restatement independently. So reproducing AA's figure validates the machinery, and CFO inherits the credibility. Net income needed no new extraction, being the indirect-method SCF's top line (`NetIncomeLoss` 65.6% of periods, `ProfitLoss` 33.2%, the `[Income starting point]` collapse only 1.2%).

**Result: the core logic is confirmed. The median ratio is exactly 1.000, and the piece most likely to have gone wrong (the YTD annual basis) contributes no error at all. But the match is only partial at the level of an individual event, and the reasons are diagnosed below.**

| AA window length | events | median \|ours\| / \|AA\| | within 25% |
|---|---|---|---|
| <= 2 quarters | 339 | **1.000** | 70.5% |
| ~1 year | 463 | **1.000** | 61.6% |
| 1-2 years | 337 | **1.000** | 36.2% |
| 2-3 years | 275 | **1.000** | 27.6% |
| 3+ years | 347 | 0.702 | 15.0% |

The median is exact out to three years, which is precisely the comparative reach of a 10-K (current plus two prior), and then degrades. The share where we *understate* AA rises monotonically with fiscal years covered: 21.9% (1 yr) to 54.3% (5 yr). **A long restatement window's earliest years never appear in any later comparative, so they are structurally unobservable.** This is limitation 2 below, now quantified, and it applies to `cfo_change` identically: magnitudes for multi-year AA events are understated, so any test using them is conservative.

### Why the rest do not tie, and the decision not to chase it

Only about 44% of events tie within 25% on the loose comparison, so the misses were diagnosed. **Tested and ruled out:**

| hypothesis | result |
|---|---|
| overlapping AA events for the same firm | **not the cause.** Firms with exactly one AA event tie 47.2%, firms with several 42.2%. A five-point gap. |
| income shifted between years, cancelling in our signed sum | **not the cause.** Summing absolute per-year changes ties 43.2% versus 44.0% signed. No better. |
| noncontrolling interests (`ProfitLoss` includes NCI, `NetIncomeLoss` does not) | explains 1 miss |
| discontinued operations | explains 10 misses |
| unit or scale errors (a clean power of ten) | explains 28 misses, 2.8% |
| the amendment channel (AA codes the 10-K/A figure, we use the comparative) | ties 81 cases the comparative misses; helps, but minor |

**What does matter is the number of fiscal years in the window**, and nothing else comes close:

| | single fiscal year | multi-year |
|---|---|---|
| firm has 1 AA event | **60.7%** | 30.4% |
| firm has several | **57.0%** | 27.5% |

**But even the cleanest cell misses 39%** (one AA event, one fiscal year, n = 349: 61% tie, 51% match to within 0.5%), and the shape of the misses is the important part. The ratio distribution is p5 0.08, p25 **1.000**, p50 **1.000**, p75 1.014, p95 15.7 -- a spike at exactly 1.000 with long tails in *both* directions. Measurement noise would give a hump around 1.0. A spike plus two tails means two different quantities.

**The explanation: our number and AA's are not the same measure.**

- Ours is *every* change in the net income line between the original filing and the last comparative, whatever caused it.
- AA's is *only the restatement's effect*, as the filer described it.

So we read high when the period's net income also moved for unrelated reasons (another revision, a discontinued-operations recast, a segment or acquisition change), and low when the restatement hit years our comparatives cannot reach. Examples from the clean cell: TE Connectivity AA -138m vs ours -3,256m (23.6x); Cleveland-Cliffs AA -67.9m vs ours -1.5m (0.02x).

**DECISION (Matt, Oct 2026): do NOT scope non-error causes of net income change into the XBRL scripts.** Identifying and subtracting every legitimate reason a period's net income moved would be a large build, it is not what the paper is about, and the payoff is small. The dNI test has already done the job it was designed for: it confirmed the anchoring, the per-line sign resolution and the YTD annual basis all work. Do not reopen this as an engineering task.

**This is the thing to remember**, because it is easy to re-encounter the mismatch and mistake it for a bug: *net income will not tie to Audit Analytics for reasons that are not errors.* That is expected, it is not a defect in the pipeline, and fixing it is out of scope.

### How to validate the CFO numbers instead (the plan)

Effort is better spent validating the **cash flow** figures directly by hand, since those are what the paper rests on. Use the NI match as a way to **stratify** that validation, because the two strata test different things:

**Stratum A, where NI ties.** Small sample. The same machinery produced both numbers, so if our NI recalculation is right here, the CFO figures should be right too -- expect close to 100% accuracy. Any failure in this stratum means something is wrong that the dNI test could not see, which would be the most valuable thing to learn.

**Stratum B, where NI does not tie.** Larger sample, because this is where a systematic calculation problem would hide. The question is whether the CFO numbers are *also* wrong in these cases, or whether the NI mismatch was purely the construct difference above while CFO is fine.

**The comparison between A and B is the actual test.** If CFO validates about equally well in both, the NI mismatch is definitional and gets documented rather than fixed. If CFO fails noticeably more often in B, there is a real calculation issue and B is where to find it.

### Rounding-precision changes pass the materiality floor

Found while checking the above: AAR Corp re-presents `ProfitLoss` 69,826,000 as 69,800,000, a $26,000 "change" that is pure rounding rather than a revision. Testing whether the later value equals the original rounded to a coarser unit:

| population | value-change rows | pure rounding |
|---|---|---|
| section subtotals (CFO/CFI/CFF) | 71,904 | **8,270 (11.5%)** |
| all SCF line rows | 455,590 | **87,788 (19.3%)** |
| net income line | 17,588 | 2,921 (16.6%) |

**`MATERIALITY_FLOOR` does not catch these**: the median pure-rounding change on a section subtotal is **$4,580**, comfortably above the $1,000 absolute floor, while its median *relative* size is 0.013%. This is limitation 6 (absolute, not scaled) made concrete, and it is the first hard evidence on validation item 1, since a measurable minority of detected changes are artifacts rather than revisions.

### The headline is robust to a relative screen, and a better version exists

Applying a relative-materiality screen to the clean-sample unexplained revisions (13,409 at 80.0% silent):

| screen: max section move > | revisions kept | % of baseline | **% silent** |
|---|---|---|---|
| none | 13,409 | 100% | **80.0%** |
| 0.1% of the section | 12,099 | 90.2% | 79.1% |
| 1% | 9,740 | 72.6% | 77.1% |
| 5% | 6,870 | 51.2% | **75.3%** |

Dropping **half** the revision population moves the headline only 80.0% to 75.3%, so rounding inflates the revision *count* but barely touches the silent *share*.

The gradient by relative size is itself a sanity check, since larger revisions are more likely disclosed as they should be, and it yields a cleaner claim than the pooled 80%:

| max section move | n | % silent | % in AA | median $ |
|---|---|---|---|---|
| <0.01% | 357 | 84.6% | 14.3% | 3,000 |
| 0.01-0.1% | 953 | 89.6% | 9.8% | 40,000 |
| 0.1-1% | 2,359 | 87.2% | 12.3% | 300,000 |
| 1-10% | 4,092 | 80.5% | 18.7% | 1,310,000 |
| **>10%** | **5,648** | **74.7%** | 24.3% | **6,100,000** |

**Even revisions exceeding 10% of the section subtotal are silent three times in four**, at a median of $6.1M. That version of the claim is immune to the rounding objection entirely and should be reported alongside the pooled figure.

**Now implemented, additively.** `001b` gained `REL_FLOOR` (0.1% of a section's own as-filed subtotal) and `ROUNDING_UNITS`, plus a line-level `is_rounding_change` flag that tests whether the comparative value IS the original rounded to a coarser unit. Every pre-existing column keeps its exact meaning and value, and the new screen appears as parallel `*_rel` columns, so previously reported figures stay reproducible and both can be shown side by side:

| grain | new columns |
|---|---|
| line (`scf_line_changes_flagged`) | `is_rounding_change` |
| section (`scf_section_adjusted`) | `subtotal_rel`, `unexplained_rel`, `subtotal_material_rel`, `unexplained_material_rel`, `all_movement_is_rounding`, `section_verdict_rel`, `n_rounding_changed`, `n_other_changed_nonround`, `rounding_difference` |
| period (`scf_period_adjusted`) | `period_type_adjusted_rel`, `n_rounding_lines`, `n_sections_moved_rel`, `n_sections_rounding_only`, `n_other_changed_lines_nonround` |
| filing (`scf_filing_summary`) | `any_unexplained_rel`, `rounding_only`, `n_rounding_lines`, `period_type_adjusted_rel` |
| filing + AA (`scf_filing_with_aa`) | `revision_rel`, `silent_revision_rel` |

**Measured effect.** Unexplained candidate sections fall 42,160 to 36,279 (-14%): 4,666 become "no movement" and 1,215 become a new `"rounding only"` verdict. At filing-period grain 2,491 periods lose unexplained status and 219 are rounding-only. **The headline barely moves: 80.0% silent to 79.1%**, on 13,409 revisions versus 12,117. Critically, the AA cash-flow-flagged count falls only 842 to 840, so the screen removes rounding without discarding revisions AA independently identified.

**One bug worth recording**, because it is the kind that looks like a finding. The first implementation left the three new rounding columns out of the post-join `coalesce(.x, 0)` at `001b` line 382. Sections present in `sc` with no component rows in `lc_flagged` therefore carried `NA`, which poisoned the period-level sums and made 2,689 periods read as "Intra-section reclass" under the relative screen where the absolute screen said "No change" -- the screen appeared to ADD movement, which it can never do. Any future column added to `section_std` must go in that `across()` too.

`001b`'s four arithmetic sanity checks still pass unchanged (768,903 sections, zero residuals exceeding the move, zero sign flips, zero flat sections made to move, decomposition exact on 700,913).

## WORKING RESULTS: the Big R disclosure decision (NOT YET VERIFIED)

**Status: exploratory.** Nothing here has been validated against filings; treat every number as provisional. The scripts live in **`old-code/exploratory/`**, which is NOT part of the pipeline chain and is run by hand:

| script | what it does |
|---|---|
| `bigr-disclosure-decision.R` | the five regression panels below, with clustered SEs and t-statistics |
| `validate-dni-against-aa.R` | reproduces AA's hand-coded income effect from our own comparison (the dNI test) |
| `diagnose-truncation-and-rounding.R` | the window-length truncation gradient and the rounding-equivalence counts |

All three read only existing parquet outputs and write nothing, so they are safe to re-run at any time.

**The question.** A restatement can be escalated to a formal 8-K Item 4.02 non-reliance filing (a "Big R") or handled as a revision without one (a "little r"). That choice *is* the materiality determination, made by the preparer and auditor and filed with the SEC. So unlike the silent-revision statistic, which infers the judgement from an absence, this observes it directly. Does the cash flow statement get escalated like the income statement?

**Sample.** AA restatement-file events matched to the panel, n = 6,865, of which 36.9% are Big R. The adjustment file is excluded because `002a` forces `restate = 0` there, which would pack the little-r class with a third and less material tier.

### Result 1: the level gap, which is the main finding

| group AA cited | n | Big R |
|---|---|---|
| **cash flow error ONLY** (sole failure) | 575 | **8.7%** |
| cash flow error + other failures | 393 | 14.2% |
| income statement error only | 498 | 34.1% |
| income statement error + other | 587 | 42.2% |
| **neither** (debt, tax, accruals, ...) | 4,812 | **41.7%** |

The last row is the falsification control and it is what makes this persuasive: debt and equity *classification* errors escalate at 41.7%, cash flow *classification* errors at 8.7%. Same database, same coding scheme, same kind of error, 5x difference. So this is not "technical classification issues are treated lightly in general" -- it is specific to the cash flow statement.

### Result 2: it holds at matched error magnitude

Magnitude is each statement's own error scaled by assets (`H - Assets ($)`, measured during the restated period), from AA's `chg_ni` for income and our `cfo_change` for cash flow:

| own-statement error size | I/S Big R | SCF Big R |
|---|---|---|
| 0 | 28.5% | 7.0% |
| 0-0.1% of assets | 36.7% | 4.8% |
| 0.1-0.5% | 37.0% | 4.9% |
| 0.5-2% | 49.1% | 17.6% |
| **>2%** | **80.1%** | **23.8%** |

The SCF sits below the I/S at every size. **A cash flow error above 2% of assets is escalated 20-24% of the time, less often than an income statement error BELOW 2% of assets (32.3%).**

### The specifications, as run (no controls, SEs clustered by cik)

`dNI` = |AA `Cumulative Change in Net Income`| / assets; `dCFO` = |our summed `cfo_change`| / assets. Assets are `H - Assets ($)`, measured during the restated period. Both winsorised at 1/99 and standardised, so logit coefficients are per standard deviation and comparable **within** a column.

**Panel A, Big R on magnitude (logit, n = 6,865, 36.9% Big R, 4,339 clusters):**

| | (1) | (2) | (3) | (4) mcap | (5) signed | (6) logs |
|---|---|---|---|---|---|---|
| dNI | 0.2826*** (6.20) | | 0.2806*** (6.16) | 0.4555*** (5.78) | | 1.0553*** (8.85) |
| dCFO | | 0.0479** (2.03) | 0.0326 (1.33) | 0.0188 (0.67) | 0.0373 (1.53) | -0.0535 (-0.69) |
| sNI | | | | | -0.2663*** (-7.51) | |
| N | 6,865 | 6,865 | 6,865 | 6,319 | 6,865 | 912 |

Wald `b(dNI) = b(dCFO)`: col (3) z = 4.77, col (6) z = 7.09, both p < 0.00001. Col (5) confirms income-DECREASING restatements escalate. Col (6) is log magnitudes on events where both are strictly positive, where the cash flow coefficient turns negative.

**Panel C, high/low magnitude x statement (LINEAR PROBABILITY MODEL, n = 2,002 pure-group events).** Coefficients are probability points, so they are comparable ACROSS groups, which the logit versions are not:

| | >0.1% | >0.5% | >1% | >2% |
|---|---|---|---|---|
| intercept (SCF, low) | 0.0487*** (4.69) | 0.0459*** (5.42) | 0.0501*** (6.10) | 0.0706*** (7.54) |
| `is_grp` (level gap) | 0.2441*** (12.12) | 0.2567*** (14.27) | 0.2632*** (14.95) | 0.2521*** (14.05) |
| `high` (within SCF) | 0.0830*** (4.47) | 0.1398*** (5.77) | 0.1793*** (5.92) | 0.1334*** (3.85) |
| `is_grp:high` (DiD) | 0.1825*** (5.05) | 0.2203*** (5.31) | 0.2362*** (4.99) | 0.3411*** (6.66) |

**`is_grp` is the result to lean on**: a 24 to 26 point level penalty on the cash flow statement, t between 12 and 15, and essentially invariant to where the magnitude threshold is set. The sole-failure version (n = 1,073) gives `is_grp` 0.2345*** (9.44) and `is_grp:high` 0.2308*** (3.78).

### Result 3: magnitude matters, but 2.5-3.5x less

Matt's prediction that the SCF slope would be flat is **rejected** -- it is significantly positive at every threshold. But the differential is large and robust (difference-in-differences, all p < 1e-6): the low-to-high jump is +8.3pp (SCF) vs +26.5pp (I/S) at a 0.1% threshold, and +13.3 vs +47.4 at 2%. In standardised per-SD logits with no controls, income magnitude gives 0.281 (z = 6.2) against cash flow 0.033 (z = 1.3), and a Wald test separates them at p = 0.0008. In logs the cash flow coefficient turns slightly negative.

**Methodological trap, recorded because it will recur.** Do NOT present the magnitude-by-statement interaction as a logit. Logit coefficients are normalised by the latent residual variance, and the two groups have base rates of 11% vs 39%, so the cross-group comparison is destroyed: the logit interaction reads 0.042 (p = 0.89), a clean null, while average marginal effects on the same data give **+1.9pp per SD (SCF) vs +19.3pp (I/S)**, a 10x gap. Use a linear probability model or marginal effects.

**Controls are deliberately omitted.** ICMW runs 5.3% to 49.9% from little r to Big R and SEC inquiry 0.9% to 6.9%; these are plausibly *consequences* of the non-reliance decision, so conditioning on them conditions on the outcome.

### What still has to be checked

- **Provenance asymmetry.** Income magnitude is AA's reported figure; cash flow magnitude is our XBRL measurement. The fix is to measure the income change ourselves -- see the dNI test above, which shows this works and needs no re-extraction.
- **`chg_ni` zeros** (validation item 12) contaminate the low-magnitude bin: 67% of events have `chg_ni == 0`, conflating "no income effect" with "never quantified".
- **Multi-year truncation** understates our cash flow magnitudes for long windows (see the dNI test), so Result 2 and Result 3 are conservative.
- **Selection.** Everything conditions on disclosure. If firms hide cash flow errors, the ones reaching AA are the hardest to hide, which biases *against* the finding -- worth stating as a conservative bound rather than a weakness.

### The objection this design cannot answer, and the fix

Scaling both by assets makes the magnitudes comparable in units, not equivalent in economics. A referee will reframe the whole result as "auditors correctly weight net income more because net income is value relevant and cash flow classification is not." That cannot be settled with this data; the answer is normative, from ASC 230's intent -- classification is the SCF's entire purpose, so a classification error defeats the statement even with net income untouched.

**Converting that argument into evidence is the path from a minimum paper to a top-tier one**, and it means showing a CONSEQUENCE for users: return prediction, future cash flow prediction, analyst cash flow forecast errors, and plausibly debt covenant and credit-model settings where CFO is the input. The claim to establish is not "firms treat SCF errors as immaterial" but "firms treat them as immaterial *and users are measurably harmed*." That requires linking revisions to returns and forecasts, so the Compustat/CRSP files already staged under `DATA_PATH` (the `future` tier in `sync-to-onedrive.R`) plus an analyst cash flow forecast source (I/B/E/S) become live inputs rather than placeholders.

## Limitations of the approach

Distinct from the Validation checklist below. That list is *things to go and check*; these are properties of the design that **remain true even after every check passes**. They belong in the paper, not in a backlog.

### 1. "Silent" means not-amended-and-not-in-Audit-Analytics, not "never disclosed"

The measure is operational: no 10-K/A or 10-Q/A changed the statement, and no AA restatement or adjustment window covers the period. A filer can revise a prior period and disclose it in **text** — a "Revision of Previously Issued Financial Statements" note, a basis-of-presentation paragraph, an immateriality assertion — without amending anything, and AA may never log it. AA is a vendor database with its own coverage criteria, not a census of disclosure.

So the headline is a **lower bound on disclosure** and an upper bound on silence. It supports "this revision never entered the channels researchers actually sample from", which is still a real and useful claim. It does **not** support "nobody was told." Reading footnote text for a sample of silent cases is the only way to bound the gap, and nothing in the pipeline attempts it.

### 2. Only periods that get re-presented are observable

Detection requires a *later* filing showing the period as a comparative. **Now measured** (see the dNI test section above): the median of our change matches AA's hand-coded figure exactly for windows up to three years and falls to 0.70 beyond, with the share understated rising from 21.9% to 54.3% as the window lengthens, because a 10-K re-presents only the current year plus two prior, so longer restatement windows are truncated by construction. A revision in a period never re-presented — the filer delisted, was acquired, stopped filing, or the period sits at the panel's right edge — is structurally invisible. Related: the panel holds ~19 periods per filer where four filings a year over 13 years would suggest ~52, and that gap has been assumed to be non-re-presented periods rather than measured.

### 3. Retrospective reclassifications required by ONGOING GAAP are not in the standards layer

**The most consequential gap, and a research gap rather than a documentation one.** `001b`'s `STANDARDS` table covers five *new pronouncements* (ASU 2016-09, 2016-18, ASC 606, 842, ASU 2016-01). It does not cover reclassifications that settled GAAP requires on an ongoing basis:

- **Discontinued operations (ASC 205-20)** — a segment disposal forces retrospective recast of prior-period cash flows. Legitimate, routine, driven by no new pronouncement, and it lands squarely in the "unexplained" residual.
- **Segment redefinition** and **fiscal-year changes**, which recast comparatives for the same reason.

Note discontinued operations was tested and ruled out as a cause of *reconciliation failures* (1.77%, below baseline) — that is a different question from whether it drives *revisions*, which has never been tested. The wave detector would not have caught these either: they are firm-specific events scattered across time, not synchronised adoption waves, so they produce no spike.

### 4. We observe tag changes, not line-item changes

A filer can retag a line with a different XBRL element while the printed statement reads **word-for-word identically**. The pipeline sees a tag disappear and another appear, and classifies it as Added / Dropped — or infers disaggregation — when a reader comparing the two filings side by side would see no change at all. The converse also happens: the wording changes while the element does not.

This is the sharper form of the tags-proxy-for-line-items caveat above. It matters most for descriptive statements like "N line items were revised" and for anything labelled disaggregation. It is **checkable but unchecked**: `plabel` (the filer's own line label) is carried through the extract, so label similarity would separate a silent retagging from a genuine presentation change without re-extracting anything. Until that is done, tag-level counts should be read as an upper bound on line-item change.

### 5. "Unexplained" is not "error"

The residual after removing standard-driven amounts is a *candidate* revision. A filer may be entitled to change presentation, may be improving it, or may be correcting a genuine mistake — the pipeline cannot distinguish these. The code says "candidate revision"; prose should resist sliding to "misstatement."

### 6. Materiality is absolute, not scaled

`MATERIALITY_FLOOR` is $1,000 everywhere, chosen because filings round to thousands. It is not scaled to firm size, assets or cash flow, so the same threshold treats a microcap and Walmart identically. **Now measured:** 11.5% of section-subtotal value changes and 19.3% of all line-level value changes are pure rounding-precision changes, and the floor does not remove them because their median size is $4,580 against a $1,000 floor. The headline survives a relative screen (80.0% to 75.3% even after dropping half the population) but the revision *count* is inflated. See the dNI test section above for the tables and the recommended fix.

### 7. Revision *events* are undercounted

The comparison is anchored on the original filing and the **last** re-presentation. A period revised three times across successive filings reads as one revision, and intermediate values are never observed. The design choice is deliberate (the last presentation is the final attestation) but it means the panel measures *whether* a period was ultimately revised, not *how often* it was revised.

## Validation checklist

What has actually been verified, and what the results still rest on that nobody has checked. Kept honest on purpose: the measured figures above are solid, but the list below is where the risk lives.

### Already verified

- Walmart FY2012–16 and Akorn 2011–14 reproduce the hand-built `Examples.xlsx` exactly (all 15 Walmart section-periods at `recon_diff = 0`). `Examples.xlsx` is committed to the repo, so this is re-checkable.
- Akorn FY2014, a documented restatement (AA `restatement_key` 48887), is correctly **not** excluded by the standards logic.
- Reconciliation: 600,144 of 603,168 testable sections (99.5%) tie.
- `001b` arithmetic: four in-script sanity checks pass — no residual exceeds the original move, no sign flips, no flat section made to move, decomposition exact on all 700,913 reconciling sections.
- Merge rule: the silent share is 73–93% across seven alternative join definitions, with the chosen rule near the conservative end.
- **Convergent validity against Audit Analytics' hand-coded income effect.** Net income is measured by the *same* machinery as CFO (same original-vs-comparative anchoring, same per-line sign resolution, same YTD annual basis, same window aggregation) and is already in the extract, because it is the top line of an indirect-method SCF, present for 98.2% of company-periods, so nothing had to be re-extracted. Comparing our summed change in net income against AA's independently hand-coded `Cumulative Change in Net Income` (n = 1,761 events with both non-zero): the sign convention is confirmed (`ours = -AA`, 80.6% agreement) and **the median ratio |ours| / |AA| is exactly 1.000 for every window up to three years**. Population-scale evidence that the comparison logic is right, and dCFO inherits it, which is stronger than hand-auditing a few dozen cases because the benchmark is independent and continuous.

### Critical — could change the headline

1. **Are silent revisions actually revisions?** No validation exists. Sample ~30 `silent_revision == TRUE` cases, open both filings, confirm the numbers genuinely differ and no disclosure exists. If a meaningful share are tagging artifacts rather than real revisions, 80% is wrong. **Nothing else on this list substitutes for it.** The agreed design for this is the two-stratum plan under "How to validate the CFO numbers instead": a small sample where our net income recalculation ties to Audit Analytics, and a larger one where it does not, so a systematic calculation problem would show up as a gap between the two.
2. **The 240-case hand audit** (in progress) — validates the detection layer generally.
3. **The 20.8% not-testable sections** (108,598 non-footing, 50,375 ambiguous, 6,762 unknown) are excluded from every headline figure and have never been hand-checked. If they contain real revisions we are *understating*; if noise, fine — currently unknown.

### Standards layer — affects the size of the residual

4. **ASC 842's `"Lease"` pattern** spans 3,163 tags and is the acknowledged most over-inclusive entry. Never measured how many genuine revisions it swallows; over-exclusion *understates* the silent count.
5. **ASU window boundaries** are set from observed spikes. Akorn proved a too-wide window falsely excludes a real restatement. Sample excluded-by-standard cases and read the filings.
6. **ASU 2016-15 excluded on "no wave" evidence** — defensible, but absence of a population-level wave does not prove absence of individual reclassifications.
7. **Is the five-standard list exhaustive?** The detector found ASC 606 and ASU 2016-01 that were missed by hand, which is evidence the list *can* be incomplete. Remaining spikes were never worked through systematically.

### Audit Analytics link

8. **The 65.1% reverse-coverage rate — now partly decomposed by `002b`.** Of 8,520 unmatched AA events: 3,422 windows end before the panel starts, 1,728 CIKs are absent from the XBRL panel, 192 windows begin after the panel ends, and **3,178 have the CIK and era present but no period inside the window** (36% of the unmatched). That last group is the one that could still be a join defect rather than genuine coverage, and it has not been read by hand.
9. **AA's `cfr` flag — now spot-checked in aggregate by `002b`, not yet by hand.** It behaves as intended: fiscal years inside a `cfr` window show section-level change at 65.6% against a 16.7% panel baseline, a 3.9x lift from a fully independent coding. The remaining work is the 47 AA-flagged-but-undetected events (`aa_validate_cf_flagged_no_change.csv`) and the 60 sampled under-characterisations (`aa_validate_section_moved_not_flagged.csv`).
10. **The row-G objection.** 69% of silent-revision firms appear in AA for *other* periods. That is the strongest available criticism and needs to become an explicit argument — AA had the firm on its radar and still did not capture this revision — rather than a footnote. Both 30.5% and 80.0% are true statements about the same data depending on the merge rule.
11. **AA dedup on `(cik, file_date)`** keeps restatement over adjustment and most-material; could be discarding relevant records.
12. **`chg_ni` is coalesced to zero in `002a`, which is wrong and should be revisited.** `chg_ni = coalesce(`Cumulative Change in Net Income`, 0L)` conflates two different things: AA recorded no income effect, and AA never quantified one. 67% of matched restatement events have `chg_ni == 0`, so this is not a corner case. It also propagates into `materiality` (`chg_ni / assets`), which inherits the same defect. Any test using the magnitude of the income-statement error is affected — it biases the low-magnitude bin toward whatever unquantified restatements look like. The fix is to keep `NA` as `NA` and let the regression drop those rows, with a separate indicator for "AA did not quantify". Flagged rather than changed, because `materiality` and `material` are used in the existing `002a` output and altering them silently would move published figures.

### Design choices never tested

12. **Last amendment vs first** as the anchor (`legacy/process-GAAP-taxonomy.R` used first; `n_amendments` is carried so this is testable).
13. **Whether /A filings' comparative columns** should count toward the silent channel (currently excluded).
14. **`is_tag_substitution`** — never checked that it catches real renames without over-catching coincidentally equal values.
15. **The 2022+ censoring claim** was *inferred* from tag deaths, not verified by confirming those periods genuinely lack later comparative filings.

## Roadmap / open tasks

Work here is sequenced in two dependent phases — do not skip ahead to phase 2 without the user's go-ahead:

1. **Phase 1 (built, validated on two companies): accurate SCF change detection.** Implemented in `001a-extract-scf-lines-and-changes.R` (see "Phase 1 detection design" above). Validated against the Walmart hand-built ground truth and against Akorn, a known restatement case. Open items before declaring Phase 1 done:
   - Validate on more filers. Banks/insurers/REITs are *not* worth hardening against — accounting papers conventionally drop financials (SIC 6000-6999), so those observations get dropped anyway. `sic`/`afs` are carried in the output for that screening.
   - Decide how to treat filings whose own SCF does not foot (`both_sides_foot == FALSE`): exclude, flag, or hand-review. These are a small minority but they are the only place reconciliation fails, and non-footing SCF tagging may itself be evidence for the paper's thesis.
   - Amendments are now a full third anchor (see design above). Two open questions: whether to use the *first* or *last* amendment as the anchor when there are several (currently last, consistent with the latest-attestation convention; `legacy/process-GAAP-taxonomy.R` used first, and `n_amendments` is carried so this can be revisited), and whether comparative columns *inside* an /A filing should also count toward the silent channel (currently they do not — comparatives come only from regular 10-K/10-Q).

   Why tag-level, not section-level: you cannot just take the change in a section's total (e.g. operating cash flow as originally filed vs. as later reported in a comparative-period filing) and call that a misstatement. That net delta conflates true misstatements with legitimate, standard-driven reclassifications — e.g. ASU 2016-09 moved excess tax benefits from share-based comp from financing to operating for essentially every filer in the same adoption window, which would look identical to a misstatement if you only looked at the CFO section total. Only by tracking which *individual tags* changed within a section can phase 2 later distinguish the two.

2. **Phase 2 (BUILT in `001b`; exploratory findings retained below): standard-driven reclassification exclusion list.** Build a reference list of tags/years driven by accounting standard updates and use it to exclude/flag those changes, isolating true misstatements from standard-driven reclassifications.

   **Method that works: empirical wave detection.** A standard-driven reclassification hits many filers in the same window with the same tag, so it shows up as a year where a tag's change rate spikes far above its own baseline, usually paired with the tag being abruptly abandoned or born. Idiosyncratic misstatements are diffuse. This was validated against known answers and then found standards that were *not* on the original list — so it should stay in-code as a detector rather than being frozen into a hand-written list, which also matters for extending past 2023.

   **Waves confirmed** (ranked by excess firms affected in the peak year):

   | standard | signature | peak |
   |---|---|---|
   | **ASC 606 / ASU 2014-09** (revenue) | `IncreaseDecreaseInDeferredRevenue` rate 0.26 → 0.67; `IncreaseDecreaseInContractWithCustomerLiability` born 1 → 1,099 users | FY2017, **569 firms** |
   | **ASU 2016-09** (excess tax benefits) | both `ExcessTaxBenefit...Operating/FinancingActivities` spike FY2015–16 then die (1,298 → 42 users) | FY2016, 254 + 166 |
   | **ASU 2016-01** (financial instruments) | `PaymentsToAcquireAvailableForSaleSecuritiesDebt` / `ProceedsFromSale...Debt` appear (debt/equity split) | FY2017, 206 + 135 |
   | **ASU 2016-18** (restricted cash) | `IncreaseDecreaseInRestrictedCash` rate → 0.78, users −80% | FY2017, 182 |
   | **ASC 842** (leases) | `RepaymentsOfLongTermCapitalLeaseObligations` → `FinanceLeasePrincipalPayments` / `OperatingLeaseRightOfUseAsset...` | FY2018–20, 175 + 155 |

   **ASC 606 is the single largest confound in the data** and was not in the original plan. **ASU 2016-15 shows no wave at all** — its eight targeted issues are either too rare or land in tags that do not move.

   **Two non-ASU classes the detector also surfaces, which must be excluded for different reasons:**
   - *Early-XBRL tagging churn (2010–2012)* — e.g. `OtherNoncashIncomeExpense` spiking in 2010–11 as users grow 137%, `AdjustmentsNoncashItems...` dying in 2012 (473 → 18 users). That is XBRL phase-in by filer size and taxonomy cleanup, not accounting. Open question: flag with the same reason code as ASUs or a separate one — "the taxonomy changed" is a weaker exclusion than "the FASB required this", and a referee may want them reported separately.
   - *Right-edge censoring (2022–23)* — `ProceedsFromIssuanceInitialPublicOffering` (−58%), `ProceedsFromIssuanceOfPrivatePlacement` (−57%), `RepaymentsOfRelatedPartyDebt` (−51%) appear to "die" in 2022. They have not: the extract stops at 2023_M12, so recent periods have fewer later filings available to serve as comparatives. **This argues for truncating the panel before 2022 regardless of Phase 2.**

   **Concept clustering works as a discovery method.** Splitting tag names on CamelCase into unigrams and adjacent bigrams, then looking for term-years where the change rate spikes above that term's own baseline, recovers every standard above and dates it — with no reference list as input. The year-by-year narrative it produces: FY2011 taxes/impairment (early-XBRL phase-in), FY2012 stock options/business combinations (taxonomy churn), **FY2015 excess benefit** (2016-09), **FY2017 securities/restricted/deferred revenue** (2016-01, 2016-18, 606), **FY2018 customer/contract** (606), **FY2020–21 lease/right-of-use** (842). Keep this in-code; it is how the list stays current past 2023.

   **Timing: the ASU signal lands on the periods whose comparatives were restated, NOT the adoption year.** Excess tax benefits spike in FY2015 — a year before ASU 2016-09 was even issued — because a firm adopting in FY2017 retrospectively restates its FY2015–16 comparatives, and `001a` compares "FY2015 as originally filed" against "FY2015 as shown in the latest filing". Exclusion windows must therefore span roughly *adoption year − 2 through adoption year*, keyed off where the rate actually spikes rather than the effective date.

   **Section-level impact, measured (this is what should drive the design):**

   | standard | tags | firm-periods | % section moved | median share of move | intra | cross | net-chg | threatening periods |
   |---|---|---|---|---|---|---|---|---|
   | ASU 2016-09 | 16 | 7,103 | 58.8% | **1.00** | 44.0% | **32.6%** | 23.5% | 3,980 |
   | ASU 2016-18 | 434 | 9,836 | 61.9% | **1.00** | 31.1% | 6.5% | **62.4%** | 6,781 |
   | ASC 606 | 408 | 15,586 | 31.8% | 0.50 | **59.4%** | 5.8% | 34.8% | 6,327 |
   | ASC 842 | 3,163 | 29,560 | 25.2% | 0.73 | **70.8%** | 9.3% | 19.9% | **8,618** |

   Two things this settles:
   - **Per change**, 2016-09 and 2016-18 are the severe ones: the section moves ~60% of the time and the tag is the *sole* driver (median share 1.00). For 606 and 842 the section moves only a quarter to a third of the time and the tag explains half to three-quarters.
   - **By volume the ranking flips.** ASC 842 touches 29,560 firm-periods — 4× ASU 2016-09 — so despite the low per-change rate it yields the most threatening periods (8,618). An earlier triage dismissed 842 and 606 as "within-section, low priority"; that was wrong on volume.

   **Each standard threatens a different outcome variable**, which is why a single blanket flag would be the wrong design:
   - **ASU 2016-09 → cross-section reclassification** (32.6% cross-section, triple any other). The only one genuinely moving cash between sections, so the direct threat to the project's core claim.
   - **ASU 2016-18 → net change in cash** (62.4%). Folding restricted cash into the cash total changes the total, not its classification.
   - **ASC 606 and ASC 842 → predominantly intra-section** (59% / 71%). They contaminate tag-level descriptive counts far more than section-level results — the same exposure as the tags-proxy-for-line-items caveat above.

   Across all four, ~25,700 threatening periods before overlap, against 267,282 total — order of 10% potentially ASU-contaminated.

   **Revised deliverable:** `001b-flag-standard-driven-changes.R` should record **which standard** and **what kind of impact** per affected row, not one `standard_driven` boolean, so exclusions can be applied per outcome variable instead of discarding periods that are harmless to the test at hand. Two layers as before: a curated reference table (tag × year-window, windows set from observed spikes) plus the concept detector retained in-code. Still open: whether early-XBRL taxonomy churn (FY2011–12) gets the same reason code as FASB-driven changes, or a separate, weaker one.

## Working with this repo

- Data files (parquet, `.tsv`, `.xlsx` inputs) are never committed — they live under the paths in `.Renviron`, outside the repo. Don't assume they're readable from a fresh checkout without that env file.
- **`001a-extract-scf-lines-and-changes.R` is where detection logic lives.** Make changes to the original/comparative/amendment comparison there. `old-code/legacy/` is reference only and should not be edited without asking; the JSON lineage and the early full-financial-statement exploration were deleted in the Oct 2026 reorganisation and exist in git history.
- **Outputs are large and live in Dropbox.** `scf_lines_parts/` alone is 451 MB across 85 files and will sync to every collaborator despite being rebuildable from the raw SEC files in ~33 min. Consider pointing `lines_dir` at local disk. Note also that arrow memory-maps parquet on read, so leaving an output open in RStudio blocks the next run's write on Windows.
- Every non-obvious rule in `001a` was derived from a specific filing that broke a simpler rule, and the counter-example is cited in the comment beside it. Before "simplifying" any of them — the conditional income-block collapse, the per-line sign resolution, the `cf_periods` restriction — check the cited case, because the obvious simplification is usually what was tried first and found wrong.
- **Tooling gotcha:** writing an R script via a Bash heredoc in this environment collapses `\\1` to `\1`, so regex backreferences in a replacement string silently become control characters `\x01`/`\x02` — which corrupts output in ways that look like data problems (words losing their first and last letters) rather than a quoting bug. Either use the Write tool for scripts containing backreferences, or avoid them: zero-width lookarounds with a plain replacement work, e.g. `gsub("(?<=[a-z0-9])(?=[A-Z])", " ", x, perl = TRUE)` to split CamelCase.
