# Fortran round-trip recovery

Goal: recovered `*FORTRAN` source that, compiled under `dubna` and
detranslated with DTRAN, matches `build/<MODULE>.dtran` instruction-for-instruction.

**Status: 83 / 83 `*FORTRAN` modules (100%) achieve exact instruction-for-instruction DTRAN round-trip match.**
(The remaining 15 of the 98 modules in `siprod.bin` are Madlen/assembly.)

## Confirmed compiler: `*FORTRAN` (Dubna Fortran `/16.07.73/`)

SIPROD Fortran modules were compiled with **`*FORTRAN`** (Фортран-Дубна, banner
`Ф О Р Т Р А Н /16.07.73/`), **not** `*FTN` (Фортран-ГДР, which emits `F/SNOSV`
/ `F/SRETNR` prologues).

- `*FORTRAN` is Dubna Monitor's default translator (also used when a deck runs
  `*CALL SETFTN:ONE,LONG` without `*FTN`).
- Runtime calls match `*FORTRAN`: `FT*002`, `FT*541`, `FT*571`, `I*DI*I`, `I*MU*I`, etc.
- Prologues use `14,VTM,*0001B; ,UJ,...` → `7,MTJ,8; 14,MTJ,10; 7,VTM,...; 7,STX,...`.

## Key codegen patterns of `*FORTRAN` (`/16.07.73/`)

- **`DATA` variables and `FORMAT` strings land before `R7`** (negative offsets
  `7,XTA,-1`, etc.). Hollerith constants like `data B /6H      /` placed before
  `R7` in DTRAN were `DATA`-initialized scalars, not inline literals (inline
  `6H` literals appear after the `INT` pool). Initializing the same scalar in a
  second `DATA` statement emits a `1,SET` record targeting its `R7 - k` slot
  (`SCHEMA`).
- **Partial `DATA` initialization of larger arrays**: `*FORTRAN` requires the
  initializer count to match the declared array size and limits `nH` constants
  to `<= 6H`. Use `EQUIVALENCE (ARR(1), ARRD(1))` with a smaller `ARRD(k)`
  array for `DATA ARRD /.../` (`RMAKR`, `WHATYP`, `PAPRAP`, `SPAUD`).
- **Scalar vs array in `COMMON` and `CALL` arguments** affects `NTR,3`/`NTR,22B`
  emission. DTRAN's `C *BLK*:LC,BLOCK,GAK/1(N)` / `C ,CONT,GAK/2` comments
  preserve the original scalar/array split; passing an array name (`A`) vs an
  element/scalar (`A(1)` / `X`) changes post-`CALL` `NTR` emissions (`APNOTF`,
  `SCHEMA`).
- **Implicit typing (`I-N` integer, others real)**: undeclared implicit scalars
  are allocated on first use, while explicitly typed `INTEGER` scalars are
  allocated after implicit scalars right before formal parameters (`SPAUD`).
  Non-`I-N` variables used as integers must be declared `INTEGER` (otherwise
  `*FORTRAN` emits `R*ST*I`, `,A+X,`, or `ASN,64-7` float tests instead of
  `15,AEX` integer compares).
- **Octal `0B` vs integer `0`**: assigning `0B` to an integer emits `,LOG,`
  before `,INT,0` (`SEKLYG`, `SEKGIR`, `SEGTAB`, `RASTXT`).
- **ACC reuse, unreferenced labels, and `DO` tails**: consecutive assignments
  referencing the previous LHS (`NUST(4) = NUST(3)`, `I56 = I64 - 1`) reuse ACC
  without reloading; unreferenced labels reset `NTR` tracking (`DOUBLE`,
  `BEGPG`, `SPAUD`); putting a separate `CONTINUE` on a `DO` loop avoids extra
  index reloads (`STANDA`).

## Tooling

| Tool | Role |
|------|------|
| `tools/siprod_roundtrip.sh NAME [src.f]` | compile with `*FORTRAN` → DTRAN → normalize → diff |
| `tools/normalize_dtran.py` | strip comments, GAK/GAL aliases, banner dates |
| `tools/siprod_roundtrip_all.sh` | batch over `fortran/` then `recovered/` (`match=83 fail=15`) |
| `tools/siprod_decompile.py` | assisted recovery |

Verified exact-match sources live in **`fortran/`** (tracked). `recovered/`
remains a scratch tree from the decompiler (gitignored).

## Exact DTRAN matches (83 / 83 `*FORTRAN` modules)

All 83 `*FORTRAN` modules in `siprod.bin` are in `fortran/*.f` and verified via
`tools/siprod_roundtrip_all.sh`:

`ADRSEK`, `ANATXT`, `APNOTF`, `BEGPG`, `BEGSTR`, `BEGTUR`, `CHAPAG`, `COMANN`,
`DOUBLE`, `ENDKOR`, `ENDPG`, `ENDSTR`, `ENDTUR`, `FILL`, `FILLS`, `FIRCAR`,
`GETSTR`, `GOSTAS`, `HEADIN`, `HOWSMB`, `IPOST`, `ISKR`, `KLAIDA`, `KOKSON`,
`KORNET`, `KORST`, `MASVAL`, `NEWMAX`, `NEWSTR`, `NOTFOR`, `NOTP`, `NUSTA`,
`ONEPLA`, `ONESTR`, `PAPAPR`, `PAPRAP`, `PILDYK`, `PRISED`, `RASKOM`, `RASPS1`,
`RASTXT`, `READMK`, `READNB`, `REDTXT`, `RMAKR`, `RNSYMB`, `SCAKOD`, `SCAN`,
`SCHEMA`, `SEGTAB`, `SEKGIR`, `SEKLYG`, `SIPROD`, `SPAUD`, `STAATP`, `STANDA`,
`START`, `SYTINT`, `TAMTXT`, `TARNYB`, `TARPOZ`, `TITLE`, `TOKREZ`, `TOPAGE`,
`TWOPLA`, `TXTRED`, `VIAPUZ`, `WHATYP`, `WRITEH`, `WRIIPO`, `WRIKOR`, `WRILIN`,
`WRIMAK`, `WRINUM`, `WRITUR`, `WRIVER`, `WRIHOR`, `ZODIS`, `BEGPUS`, `DOKUM`,
`KORTEL`, `NEKOD`, `NUMER`.

## Non-Fortran (Madlen/asm) modules (15)

The remaining 15 library members have no `*FORTRAN` frame and were written in
Madlen assembly:

`#W24#`, `AIRB`, `AORB`, `IBIT`, `KCOUNT`, `KONSTA`, `NOTA`, `RASPI`, `RINT`,
`RSYMB`, `RWBIT`, `SKZONA`, `SYTOBIN`, `WCPABH`, `WRNGR`.
