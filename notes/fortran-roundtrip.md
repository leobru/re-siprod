# Fortran round-trip recovery

Goal: recovered `*FORTRAN` source that, compiled under `dubna` and
detranslated with DTRAN, matches `build/<MODULE>.dtran` instruction-for-instruction.

## Confirmed compiler: `*FORTRAN` (Dubna Fortran `/16.07.73/`)

SIPROD Fortran modules were compiled with **`*FORTRAN`** (Фортран-Дубна, banner
`Ф О Р Т Р А Н /16.07.73/`), **not** `*FTN` (Фортран-ГДР, which emits `F/SNOSV`
/ `F/SRETNR` prologues).

- `*FORTRAN` is Dubna Monitor's default translator (also used when a deck runs
  `*CALL SETFTN:ONE,LONG` without `*FTN`).
- Runtime calls match `*FORTRAN`: `FT*002`, `FT*541`, `FT*571`, `I*DI*I`, etc.
- Prologues use `14,VTM,*0001B; ,UJ,...` → `7,MTJ,8; 14,MTJ,10; 7,VTM,...; 7,STX,...`.

## Key codegen patterns of `*FORTRAN` (`/16.07.73/`)

- **`DATA` variables land before `R7`** (negative offsets `7,XTA,-1`, etc.).
  Hollerith constants like `data B /6H      /` or `data P /6H*P    /` placed
  before `R7` in DTRAN were `DATA`-initialized variables, not inline literals.
- **Scalar vs array in `COMMON`** affects `NTR,3`/`NTR,22B` emission on
  assignments. DTRAN's `C *BLK*:LC,BLOCK,GAK/1(N)` / `C ,CONT,GAK/2` comments
  preserve the original scalar/array split.
- **Implicit typing (`I-N` integer, others real)**: non-`I-N` variables used as
  integers must be declared `INTEGER` (otherwise `*FORTRAN` emits `R*ST*I`,
  `,A+X,`, or `ASN,64-7` float tests instead of `15,AEX` integer compares).

## Tooling

| Tool | Role |
|------|------|
| `tools/siprod_roundtrip.sh NAME [src.f]` | compile with `*FORTRAN` → DTRAN → normalize → diff |
| `tools/normalize_dtran.py` | strip comments, GAK/GAL aliases, banner dates |
| `tools/siprod_roundtrip_all.sh` | batch over `fortran/` then `recovered/` |
| `tools/siprod_decompile.py` | assisted recovery |

Verified exact-match sources live in **`fortran/`** (tracked). `recovered/`
remains a scratch tree from the decompiler (gitignored).

## Exact DTRAN matches

| Module | Notes |
|--------|-------|
| `PILDYK` | `DO I = FROM, TO, STEP` + `CALL RSYMB` |
| `MASVAL` | `DO I = 1, N` + `A(I) = V` |
| `FILLS` | `COMMON /STR/` scalar arithmetic + `CALL FILL` |
| `ENDSTR` | `IF (... .LT. 1) GO TO` + `ENDPG`/`BEGPG`/`TOPAGE` |
| `WRITEH` | `DATA P /6H*P    /`, `IF (GOT .EQ. 1) GO TO`, overlay calls |
| `HOWSMB` | `COMMON /WHO/ W1, W2` scalars, `DATA B /6H      /`, `CALL RSYMB` |

## Non-Fortran (Madlen/asm) modules

About 10 library members have no `*FORTRAN` frame (e.g. `IBIT`, `KCOUNT`,
`NOTA`, `#W24#`, `RWBIT`, `SKZONA`, `AORB`, `WCPABH`, `RSYMB`, `KONSTA`,
plus `AIRB` / `RINT` / `SYTOBIN` / `WRNGR` / `RASPI` which use `KONSTA` + `ENTRY`).
Those were written in Madlen, not Fortran.
