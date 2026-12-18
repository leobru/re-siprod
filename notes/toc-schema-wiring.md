# TOC support: SCHEMA wiring and TURINYS header

## Short answers

- **SCHEMA top-level directives:** none required. The dispatcher already only knows `*HCH/*IPO/*NOT/*RED/*SUB/*END/*REP/*STA` ([fortran/SCHEMA.f](../fortran/SCHEMA.f) `M3`). TOC is meant to ride on *RED headings and job end, not a new block type.
- **TURINYS header:** **not modifiable** from the input language. [fortran/BEGTUR.f](../fortran/BEGTUR.f) hardcodes `DATA ITUR /6HTURINY, 6HS/` and always paints those 7 characters centered into the TOC buffer. (The `toc/`
variant below makes it settable: `*TUR title`.)

## What the unused routines expect

```mermaid
flowchart LR
  heading["*T / *MD / HEADIN writes heading"] --> WRITUR
  WRITUR -->|"first time"| BEGTUR
  BEGTUR -->|"title TURINYS"| E2["TOC buffer E2"]
  WRITUR -->|"STR + ND2 + dots"| E2
  endJob["*END / job end"] --> ENDTUR
  ENDTUR -->|"PRINT 22A6"| printer[АЦПУ]
```

- **WRITUR** — append one TOC line from `/STR/` (`IS2..IS3`) and page number `ND2`; auto-calls **BEGTUR** when `J1≠10`.
- **BEGTUR** — init `/FOR/`, `/JAU/`, first sheet via **BEGPUS**, write fixed **TURINYS**.
- **ENDTUR** — dump accumulated sheets with `PRINT`.
- **HEADIN** — chapter (`H2≠2` → new page + **TITLE**) vs section (`H2=2` → indented **DOUBLE**); still never calls WRITUR.
- **ENDPUS** — unresolved `SUBP` of WRITUR (not in `siprod.list`); must be supplied or WRITUR cannot load.

## What to wire (not new SCHEMA block names)

| Place | Change |
| --- | --- |
| [fortran/SPAUD.f](../fortran/SPAUD.f) `*T` / `*MD` (after TITLE has text in `/STR/`, before it is discarded) | `call WRITUR` so normal centered headings enter the TOC |
| [fortran/HEADIN.f](../fortran/HEADIN.f) | after heading is formatted, `call WRITUR`; SCHEMA/SPAUD must also set `/HED/ H2` and actually `call HEADIN` (today nothing does) |
| [fortran/SCHEMA.f](../fortran/SCHEMA.f) `*END` path (~176) | after final page flush, `call ENDTUR` so the TOC prints |
| Library | add **ENDPUS** (empty `RETURN` for one-page TOC, or real page-advance semantics if multi-page is desired) |

Optional control (still under *RED, not a new SCHEMA block): a `REGIM` flag or small SPAUD command to enable/disable collection so every `*T` is not forced into the TOC.

Timing caveat: **TITLE** calls **ENDSTR** and clears the line; WRITUR must see the heading in `/STR/` (or be taught to read `/INS/`) at the right moment—likely a one-line hook inside TITLE after the centered line is built, or a thin wrapper used by SPAUD/HEADIN.

## Header modifiability

```21:36:fortran/BEGTUR.f
      data ITUR /6HTURINY, 6HS     /
      ...
      call RNSYMB(ITUR, 1, E2(N2), N1, 7)
```

No COMMON, argument, or input command feeds that string. Changing the printed title means editing BEGTUR (or patching the binary DATA). There is no `*TURINYS текст` (or similar) in the recovered language.

## Implemented (toc/, opt-in)

The faithful sources in `fortran/` are untouched; `toc/*.f` is compiled into
the job ahead of `*PERSO:672702` (`tests/siprod/run.sh -T`) and overrides the
library `SCHEMA`, `TITLE`, `BEGTUR`, `BEGPUS`, `WRITUR` and `ENDTUR` (ENDPUS
is no longer referenced).

- **SCHEMA:** one new top-level card after all, `*TUR [title]` (M3 entry 9),
  handled like `*STA`: sets `/TUR/ TURON=10`, `J1=0`. The rest of the card,
  leading blanks skipped, up to 24 characters, goes to `/TUR/ TURN, TURT(4)`
  (24 > 20 = INNEHÅLLSFÖRTECKNING, the longest of EN/DE/FR/ES/IT/PT/FI/ET/
  SV/DA/NO; letters with diacritics are not in the printer set and print as
  blanks). At the end of the run, if any entry was written (`J1=10`), calls
  **ENDTUR**.
- **BEGTUR:** centers `TURT` (cut to the column width `F6`) when `TURN > 0`,
  otherwise TURINYS exactly as the library does.
- **dispak `*fortran` pitfall:** octal constants in `DATA` (`40B`) get extra
  high bits (they print as 0 under `I`). TITLE's `M = K0` (`0B`) vs `KB`
  (`40B`) still works because both are skewed alike; new code compares a
  byte fetched into `M = 0` with decimal 32.
- **TITLE:** hook at label 15 (after any page break, so `ND2` is the heading's
  page): `if (MEDIUM .ne. 10) call TURADD(I1, I3 - 1)` — `*T` only, `*MD` is
  not collected. HEADIN is still not wired.
- **TURADD:** strips leading blanks, truncates to width−6 (≥ 2 dots + page
  number), puts the text in `/STR/` at `IS2`, calls WRITUR, restores `/STR/`.
- **WRITUR:** instead of calling the missing ENDPUS while `F2 ≤ F5`, calls
  BEGPUS when the line within the sheet (`F2`, less 109 on sheet 2) is past
  `F5`. Columns fill the whole text height, rows 5–64 like body pages.
- **BEGPUS:** sheet 2 starts at line `F4 + 109 + 1` (word 2399; 2400 is not
  a multiple of 22) instead of `F4 + 2400 + 1`, a word offset used as a line
  number, outside `E2(4800)`. The buffer holds 2 sheets (2-up: 4 columns;
  wide: 2 pages); 101 beyond that. Also sets `F7 = F3 + F6 − 5` for the
  current column (BEGTUR's F7 is wrong for the right column).
- **ENDTUR:** per sheet a `1H1` and `F5 + F8` lines (top + text + bottom,
  67 like a normal sheet; the library adds `F4` again), sheet 2 from word
  2399; sheet loop `if (N .gt. 0)` instead of `.eq. 1`.
- Header: `TURINYS` or the `*TUR` title, sheet 1 only.
- Tests: `cases/tur-{basic,wide,spill,sheet2,wide2,err101,title}` (always run with
  `-T`); `run_all.sh -T` confirms all pre-existing cases are unchanged.

## Prerequisites already known from the harness

- One-page TOC works with empty ENDPUS (`make toc` / `toc-basic`).
- Multi-page via WRITUR alone is unfinished (ENDPUS call site is inverted vs `BEGPUS`).
- Geometry comes from current `/PAGE/`, `/STR/`, `/REGIM(1)/` at first WRITUR—same as the active *RED layout.
