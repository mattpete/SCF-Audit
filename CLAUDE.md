# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Start here if you are new to this project

**Collaborators:** Matt Peterson (lead) and Andrew Clark (PhD student, joined Oct 2026).

**What this is.** An archaeology of the Statement of Cash Flows. For every 10-K and
10-Q since 2002 we read the cash flow statement *as originally printed*, compare it
against the same period *as re-presented in a later filing's comparative column*,
and ask whether anything that changed was ever disclosed. Earlier work found that
most of it was not.

**How it is measured.** We read the **printed line items out of the filing text**.
The text comes from the WRDS SEC Analytics Suite; a script finds the statement
inside it; a model transcribes the numbers; arithmetic checks say whether the
transcription can be trusted. All of that lives in `001-sec-filing-extraction/`,
which is the project.

**The earlier XBRL-tag approach is retired** to `old-code/`, with its full write-up
in `old-code/NOTES-xbrl-track.md`. It is kept because its figures were measured and
its design decisions were each forced by a specific filing, and because the
downstream work it reached — the Audit Analytics link, the disclosure-decision
tests — is still the plan, just fed from filing text instead. Do not treat it as the
current method, reach for it when building something new, or carry its script
numbering anywhere.

**State of play (Dec 2026).** Steps 001 and 002 are finished: the filing list is
built (913,756 rows, 780,364 filings to fetch, 24,065 filers) and the statement text
is collected (753,484 filings; 26,880 hold no usable text; locating hits 96.6% on a
freshly drawn holdout). Step 003, the transcription, has **953 statements done of
481,814 located** — it runs in harness, batch by batch. Step 004 checks the
arithmetic and queues the failures. Step 5, comparing filings to find the revisions,
is not built.

**You need two data paths before anything runs.** The repo holds code only; no data
is committed. Create `.Renviron` at the repo root (gitignored, machine-specific):

```
SEC_DATA_PATH = "C:/Users/<you>/OneDrive - The University of Alabama/SCF Audit/SEC Extraction"
SCF_WHO       = "matt"
DATA_PATH     = "C:/Users/<you>/OneDrive - The University of Alabama/SCF Audit/Data/"
```

- `SEC_DATA_PATH` — everything this project reads and writes. **No trailing slash**,
  and these scripts build paths with `paste0`, not `file.path`, which strips it.
- `SCF_WHO` — your name in lower case (`"matt"` / `"andrew"`). Names your progress
  log and decides which filings are assigned to you, so two people can collect at
  once without writing the same file.
- `DATA_PATH` — read only by `001b-build-entity-screen.R`, which needs
  `comp_company.parquet` and `crsp_ccmlink.parquet` from it. **Trailing slash
  matters.** It also holds the two licensed Audit Analytics exports
  (`restatement-data-031425.xlsx`, `adjustment-data-021626.xlsx`) and the
  Compustat/CRSP files the consequence tests will need. The AA exports must come
  from Matt and are **not redistributable**.
- `DROPBOX_PATH`, `XBRL_DATA_PATH` — only `old-code/tools/sync-to-onedrive.R` reads
  them. Not needed.

**Run scripts from the repo root** so `.Renviron` loads and the relative
`source("001-sec-filing-extraction/000-inventory-helpers.R")` resolves.

**Reading order.** The four steps below → how a transcription is checked → current
state → what's next. Then `001-sec-filing-extraction/README.md`, the single
reference for this track: measured hit rates, the parameter sweeps, the traps that
pass every structural test, and the reason the 500-filing sample cannot be redrawn.
That detail is deliberately kept out of this file, which loads every session.

**The one rule that will save you time.** Nearly every non-obvious rule in these
scripts exists because a specific filing broke the obvious version, and that
counter-example is named in the comment beside it. Before simplifying anything, read
the cited case — the simpler approach is usually what was tried first and found
wrong. The same goes for the figures in this file: they are measured, not estimated,
so if your run disagrees, something changed and it is worth finding out what.

## The research question

Do auditors and preparers scrutinise the SCF with the same rigour as the balance
sheet and the income statement?

The tension motivating the project: classification errors are conventionally treated
as immaterial, and that is often defensible for the balance sheet or income
statement, where classification does not change bottom-line totals. But for the SCF,
classification *is* the statement's entire value proposition — moving an item
between operating, investing and financing changes nothing about net income or total
assets, yet it is the exact distinction users of the SCF rely on. A materiality
framework built for the other two statements may be the wrong lens for the SCF.

The hypothesis: there are many undisclosed SCF reclassifications, and where issues
are disclosed they are often characterised as immaterial even when numerically
material by conventional thresholds.

Two consequences for the design, both of which the measurement has to support:

- The **disclosed** channel (a 10-K/A or 10-Q/A amendment) has to be tracked
  separately from the **silent** channel (a figure quietly changing in a later
  filing's comparative column).
- Detection has to work at the **individual line item**, not the section subtotal. A
  reclassification recharacterises *where* a cash flow appears without moving the
  reported total, so a standard "did net income change" restatement screen misses it
  entirely.

**The claim the project is built to support** is at the statement level: what
proportion of cash flow statements carry a revision that was never disclosed. It is
binary per statement — did this SCF change, and was it disclosed — which is what
makes it robust.

## Why the measurement is filing text and not XBRL

Three reasons, in the order they matter.

1. **XBRL sees a tag, not a line item.** A filer can retag the same line with a
   different element and nothing economic changes, and the converse happens too —
   the printed wording changes while the element does not. So tag-level counts are
   an upper bound on line-item change, and anything labelled "disaggregation" is
   suspect. Reading the printed statement removes the problem rather than bounding
   it.
2. **XBRL starts in 2009.** Audit Analytics coverage and I/B/E/S cash flow forecasts
   both want earlier years. Filing text reaches back to **2002**.
3. **Matt's position: the XBRL data is too messy for this.**

The text track is **the full sample, 2002–2025**, not a pre-XBRL patch bolted onto
an XBRL panel. Where the two overlap, two methods agreeing is far stronger evidence
than either alone, and it is the obvious way to settle whether silent revisions are
real revisions. Reusing the *comparison logic* from `old-code/001a` is fine and
intended; merging the *data* is not.

## Architecture

All scripts live in `001-sec-filing-extraction/`, flat. **The number is the big
step, the letter is the order inside it.**

| step | scripts | what it does |
|---|---|---|
| **001** build the filing list | `001a-build-filing-inventory.R`, `001b-build-entity-screen.R` | one row per filing we could ever want, with every screen recorded as a **column** rather than applied as a filter |
| **002** pull the statement text | `002a`–`002c` scan, `002d` locate, `002e` export, `002f` run one wave, `002g` run waves until done | finds each statement inside the filing text and files the text into a permanent store partitioned by year |
| **003** transcribe | `003a-claim-extract-batch.R`, `003b-file-extract-batch.R` | hands out a batch of statements as text files, then turns the model's JSON back into rows |
| **004** check and requeue | `004a-footing-status.R`, `004b-entity-check.R`, `004c-stage-rescan.R`, `004d-draw-check-sample.R` | one row per filing saying whether its statement adds up, plus a worklist of what to re-read and a drawn sample to read against the filings |
| step 5, find revisions | not built | compare each period as originally filed against the same period re-presented later, line by line |

- `000-inventory-helpers.R`, `000-grid-helpers.R` and `000-frame-builder.R` are
  **libraries** — sourced, or called as a subprocess, never run by hand.
  `000-frame-builder.R` holds the one implementation of the dollar rescaling and the
  footing tests, and `003b` calls it as a subprocess so the two cannot disagree.
- `dev-*` are **not part of a run**: the superseded anchored locator, the holdout
  draw, a text export for reading by hand, and the grid-versus-SSH equivalence check.
- `002a`–`002c` each have a `-grid` twin that runs the same scan as a 100-slice SGE
  array job on the WRDS grid instead of over one SSH connection, and `002f` picks
  between them. The patterns are not copied: the grid script reads them out of its
  SSH twin at run time, so they cannot drift.
- `diagnostics/` and `legacy/` inside the folder are reference, not part of a run.

Data folders under `SEC_DATA_PATH` are named for the script that writes them —
`001a-filing-inventory/`, `002-statement-text/`, `003b-line-items/`,
`004-extract-status/` and so on. Where several substeps of one step write into the
same folder, it takes the step number alone. The README has the full layout;
`003b-line-items/` is the dataset.

**Two people work this at once, so nobody writes a shared file.** The inventory is a
cached join, rebuilt by re-running `001a`. Progress lives in append-only per-person
logs at `001a-filing-inventory/logs/progress_{SCF_WHO}.csv`. Filings are assigned by
CIK, so a firm is never split and assignment does not reshuffle as the inventory
grows. Claim work with `inv_todo()`, record it with `inv_log()`.

**The model never picks its own work and never logs it.** Claiming is a script
(`003a`), logging is a script (`003b`), and the model only ever reads `src/c###.txt`
and writes `res/c###.json`. That is what stops work being marked done that was never
transcribed, and it is what makes two people's runs comparable.

Storage, measured: **18.6 GB raw, ~6 GB compressed** for 780,364 filings at 25.6 KB
each. Statement text goes into parquet partitioned by year, *not* 780k loose files —
OneDrive syncs per file and every collaborator would download all of them.

## How a transcription is checked

The printed statement foots: the filer typeset it and the auditor signed it. So a
transcription that foots is almost certainly correct, which is the free validation
that lets a cheap model do the reading, and it is also the escalation trigger — send
only the failures to a stronger model. Three identities per period column, all in
`000-frame-builder.R`:

| check | identity | tolerance |
|---|---|---|
| outer | operating + investing + financing + FX + discontinued = net change in cash | `NET_TOL <- 3` |
| roll-forward | beginning cash + net change + other = ending cash | `NET_TOL <- 3` |
| inner | the lines under a section sum to that section's own subtotal | `sec_tol(k) = max(FOOT_TOL, ceiling(sqrt(k)))` |

`FOOT_TOL <- 1` is one printed unit, so $1k in a statement printed in thousands.
`NET_TOL <- 3` is derived, not guessed: five rounded terms plus a rounded subtotal.

Two rules worth knowing before touching this:

- **An inner total is not a component.** Summing "Total adjustments" alongside the
  lines it totals double-counts. Plain reading excludes inner totals; they become
  the terms only as a fallback.
- **The outer checks only test subtotals.** The inner check was added 4 Dec 2026
  precisely because a reader could drop or misread a line inside operating while
  copying the operating subtotal correctly off the page, and pass everything.

## Current state (7 December 2026)

| | |
|---|---|
| filing list | 913,756 rows, 780,364 to fetch, 24,065 filers |
| entity screen | 13,366 filers with listed common equity, 494 debt-only utilities, 42,297 excluded; **22 cases with known answers, all correct** |
| text collected | 753,484 filings; 26,880 no usable text; locating **96.6%** on a fresh holdout |
| transcribed | **953 of 481,814** located statements |
| outer checks | 2,077 of 2,129 period columns foot (**97.6%**); 925 of 953 filings clean |
| inner check | 5,882 of 6,267 sections foot (93.9%); **304 period columns pass the outer checks and fail this one** |
| queued | 28 filings — 22 arithmetic, 6 missing a subtotal |

Those figures moved on 7 Dec 2026, when the 58-filing arithmetic queue was read
rather than re-transcribed. **Not one of the seven filings opened was a bad
transcription** — the numbers matched the filings and the subtotal-matching
patterns were wrong, so 36 filings left the queue without anyone paying for a
re-read. Four caption rules changed, each named in `000-frame-builder.R` beside
the filing that forced it: a subtotal need not say "Net" (Abbott writes
`Cash Flows (Used in) Financing Activities`); words may sit between "effect of"
and the currency word (Akorn writes `Effect of changes in exchange rates`); an
unqualified caption beats a "continuing operations" one where both exist (Adams
Resources words operating and investing alike); and a colon marks a heading only
where the heading and the subtotal are otherwise identical (Agway prints a real
subtotal with a trailing colon).

**The fourth of those nearly went in silently and is the cautionary tale.** One
`grepl` in that file lacked `perl = TRUE`. It had never mattered, because every
pattern was plain — but a lookahead cannot compile without it, the error landed
in a `tryCatch` that returns the data unchanged, and the pass that works out
which period column a lone printed number belongs to stopped running. No error
printed. 2,896 values sat in the wrong column and within-section failures went
from 322 columns to 1,202. **Measure a pattern change against a rebuild of the
previous patterns on the same input, not against the stored file** — the stored
file did not even carry the within-section columns, so there was nothing to
compare to until the old version was re-run.

**Whether a transcription is accurate beyond its arithmetic is barely checked.** A
line read into the wrong column, or a caption transcribed loosely, survives all
three identities, so the only way to know the error rate is to read filings and
score them. `004d` draws the sample and writes the sheet: **31 statements drawn,
1 scored** — Adams Resources FY2023, a pass. 25 Walmart statements also sit in
`_validation-walmart/` and have not been scored.

Two things about that sample worth knowing before reading anything off it. The 953
transcribed statements are **not a random slice of the corpus** — `003a` hands out
work by CIK, so whole firms arrive at once and Adams alone is 93 of the 953. A
random draw from this pool measures how accurately *these* statements were read,
which is the question, and says nothing about coverage. And at 889 of 953 filings
clean, a 30-statement draw is nearly all filings that already foot; the queued 64
are a separate stratum and need drawing on purpose.

## What's next, in order

1. **Read one statement from each of the six clusters behind the 304 inner-check
   failures.** AAR carries 87 of them, AMD 44, IKON 40, Abbott 37, Cheniere 23,
   Alaska Airlines 21. That concentration means a structural cause per company
   rather than random misreading, so six filings read by eye would say how much of
   the 304 is real — and the arithmetic queue, read the same way on 7 Dec, turned
   out to be the patterns and not the transcriptions every time.
2. **Score the 30 statements `004d` has already drawn.** The sheet is
   `004-extract-status/hand-checks/checks_matt.csv`, with each statement's numbers
   laid out as the filing prints them in `hand-checks/lines/{accession}.csv` and
   the sheet naming the `src/c###.txt` the model actually read. Thirty read side
   by side would settle the accuracy question above.
3. **Keep transcribing.** It is the only thing that moves the sample.
4. **Refresh the inventory's `extracted` flag** — it says 494 where the progress logs
   say 953. Assignment reads the logs so nothing is handed out twice, but every count
   taken off the inventory is behind.
5. **Build step 5.** Mostly `old-code/001a` already: map the line-item store onto the
   shape its comparison logic expects, keeping the original / last-comparative /
   amendment anchoring and the silent-versus-disclosed split.

## Downstream, still the plan

All of this was built and measured on XBRL, is written up in
`old-code/NOTES-xbrl-track.md`, and needs rebuilding on the text data. The logic
carries; the input changes.

- **The Audit Analytics link.** The filing panel is the main table and AA is
  left-joined onto it, because AA only records a restatement once a filer
  *discloses* it: a period where we find a revision and AA has nothing is a silent
  revision, invisible to any study that samples from AA. AA's own label for this
  phenomenon is the string `"Cash flow statement (SFAS 95) classification errors"`,
  and it behaved as an independent check on the XBRL measure, which makes it the
  best external validation available.
- **The standards layer.** ASU 2016-09, ASU 2016-18, ASC 606, ASC 842 and
  ASU 2016-01 each forced retrospective reclassifications that look exactly like a
  misstatement if you only watch a section total. These are facts about the
  accounting, not about XBRL, so they will reappear in the text data and have to be
  subtracted again — with the rule that **a disclosed correction beats standard
  attribution**, which is what rescued a real restatement from being explained away.
- **The disclosure decision.** A restatement can be escalated to a formal 8-K Item
  4.02 non-reliance filing (a "Big R") or handled as a revision without one. That
  choice *is* the materiality determination, made by the preparer and auditor and
  filed with the SEC, so it observes the judgement directly instead of inferring it
  from an absence.
- **The consequence tests, which are what lift this from a minimum paper to a
  top-tier one.** Establishing that firms treat SCF errors as immaterial does not
  establish that anyone is harmed. Candidates in rough order of tractability: future
  cash flow prediction, returns around the revealing filing, analyst cash flow
  forecast errors (I/B/E/S), and covenant or credit-model settings where CFO is a
  direct input. Compustat and CRSP are already staged under `DATA_PATH`; I/B/E/S is
  not and would need acquiring.

## Settled decisions, not up for re-litigation

- **No EDGAR scraping.** Everything comes from WRDS. Settled; do not revisit it or
  propose it.
- **Transcription happens in harness, in batches** — not through the paid Batch API.
  Matt's decision, 2026-11-19. Do not propose the API route or quote its cost unless
  asked.
- **Screens are labels, not gates.** Every screen is carried as a column so the
  sample definition stays open. Before proposing to drop a group, say in one line
  what that group could be used to *test*: debt-only filers have public debt and no
  equity analysts, which makes them the best setting for a covenant test and useless
  for a returns test, not noise.
- **Full line items and subtotals**, both 10-Ks and 10-Qs, 2002 onward, individual
  printed line items rather than aggregator data.
- **WRDS credentials** come from the OS keyring as `keyring::key_get("wrds-user")`
  and `keyring::key_get("wrds-password")`. Older scripts elsewhere use `"wrds user"`
  and `"wrds pw"` with a space; those are wrong.
- **Do not route around the WRDS 10-slot cap** with `ssdwork.q` without asking WRDS
  first.

## Working with this repo

- **Data is never committed.** Parquet, `.tsv`, `.xlsx` and `.csv` outputs all live
  under the `.Renviron` paths, outside the repo. Don't assume a fresh checkout can
  read anything.
- **The Audit Analytics exports are licensed and not redistributable.** Anything
  AA-derived needs licensing checked before it goes into a shared folder.
- `002-locator-pilot/cache/dev_d.rds` and `loc_d.rds` are the only record of which
  filings the README's measured figures refer to and **cannot be regenerated**.
  Never overwrite them.
- Andrew needs `SEC_DATA_PATH`, `SCF_WHO = "andrew"` and `DATA_PATH` in his own
  `.Renviron`.
- **Pull before push.** Andrew commits to `main` too.
- `old-code/` is reference only. Don't edit it, and in particular leave
  `old-code/000-utilities-functions.R` alone.
- Arrow memory-maps parquet on read, so leaving an output open in RStudio or a VS
  Code R session blocks the next run's write on Windows ("user-mapped section open").
- **Tooling gotcha:** writing an R script via a Bash heredoc in this environment
  collapses `\\1` to `\1`, so regex backreferences in a replacement string silently
  become control characters — which corrupts output in ways that look like data
  problems rather than a quoting bug. Either use the Write tool for scripts
  containing backreferences, or avoid them: zero-width lookarounds with a plain
  replacement work, e.g. `gsub("(?<=[a-z0-9])(?=[A-Z])", " ", x, perl = TRUE)` to
  split CamelCase.
- There is no application code, package or test suite. Scripts self-validate with ad
  hoc checks against known filings, left at the bottom of each script. They are
  exploratory, not meant to run unattended.
