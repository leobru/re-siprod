C=======================================================================
C     SCHEMA - Main SIPROD driver (*MAIN SCHEMA).
C
C     Reads top-level block directives (*HCH, *IPO, *NOT, *RED, *SUB,
C     *END, *REP, *STA) from punched cards, configures page geometry
C     and mode flags, dispatches each block to REDTXT (*RED) or to the
C     appropriate generating overlay via LOADGO (WRITEH, WRIIPO,
C     NOTFOR, PAPAPR), and feeds generated *RED cards through SPAUD.
C
C     TOC variant (not in the shipped library): a top-level *TUR card
C     sets /TUR/ TURON=10, so every *T heading is entered in the table
C     of contents (TITLE -> TURADD -> WRITUR), printed by ENDTUR at *END.
C     The rest of the *TUR card (leading blanks skipped, up to 24
C     characters) is the TOC title (/TUR/ TURN, TURT) instead of
C     TURINYS, so *TUR must be the last directive on its card.
C
C     Parameters: none (entry point; communicates via COMMON blocks).
C     Errors: KLAIDA(100) on unknown block keyword.
C
C=======================================================================
C     SIPROD COMMON BLOCKS (COMPLETE SYSTEM REFERENCE)
C=======================================================================
C
C     --- 1. INPUT, SCANNER, AND LINE/PAGE BUFFERS ---
C
C     /INS/ (27 words): INS(24), I1, I2, I3
C       Current input card unpacked as 6-char BESM-6 ISO words (up to
C       14 words = 84 chars; 72 significant on card input, 84 from the
C       internal card buffer EGO2).
C       I1: start column of current text segment in INS.
C       I2: first non-blank column on the card.
C       I3: column after the last non-blank character (72 if full).
C
C     /SCANER/ (3 words): SC1, SC2, SC3
C       Lexical scanner state maintained by SCAN.
C       SC1: 1-based cursor position in INS (advanced by SCAN).
C       SC2: character class returned by SCAN (5-bit code from ITAB):
C            1=F  2=T  3=S  4=/  5=G  6=P  7=*  8=space  9=C  10=H
C            11=D 12=N 13=O 14=W/( 15=M 16=R 17=E 18=K 19=digit
C            20=letter/other  21=L  22=$  23=U  24=A  25=)
C       SC3: reserved/unused.
C
C     /STR/ (27 words): STR(24), IS1, IS2, IS3
C       Current formatted output line buffer (up to 128 cols in 22+
C       words).
C       IS1: next write column in STR.
C       IS2: left text margin column on sheet (1..128).
C       IS3: right text margin column on sheet (1..128).
C
C     /EGO/ (13401 words): shared master buffer with two main views:
C       Page/table view: E1(2400), E2(2400), E3(2400), E4(6201)
C         E1: active sheet image (up to ~109 lines x 22 words = 132
C             chars/line, printed 128 chars/line by ENDPG).
C         E2, E3: overflow sheet images 2 and 3 for multi-page tables.
C       Card-queue / TOC view: E1(7200), E2(1400), E3, E4(4800)
C         E2(1400): queue of up to 100 generated 14-word (84-char)
C             *RED cards produced by *HCH/*IPO/*NOT/*SUB (via WRIKOR/
C             ENDKOR or RMAKR/PAPRAP) and consumed by GETSTR (RUSIS=1).
C         E3: number of queued cards in E2 (0..100).
C         E4(4800): two 2400-word sheet images for table of contents
C             (BEGPUS/BEGTUR/WRITUR/ENDTUR).
C
C     /NDAB/ (4 words): ND1, ND2, ND3, ND4
C       Current page position ("dabartinis" = current).
C       ND1: current line number on the sheet (1-based).
C       ND2: current page number.
C       ND3, ND4: reserved/unused.
C
C     /PAGE/ (6 words): P1, P2, P3, P4, P5, P6
C       Active page margins copied from FORMA(3..8):
C       P1: left margin (blank cols before text).
C       P2: text width in columns.
C       P3: right margin.
C       P4: top margin (header lines before first text line).
C       P5: text height in lines.
C       P6: bottom margin.
C
C     /FORMA/ (16 words): FORMA(16)
C       Two 8-word page geometry records: (1..8) base page format,
C       (9..16) active/temporary format (e.g. modified by *MCS).
C       Per 8-word record: (1) sheet width, (2) sheet height,
C       (3) left margin, (4) text width, (5) right margin,
C       (6) top margin, (7) text height, (8) bottom margin.
C       FORMA(11), FORMA(12) hold active *MCS left offset and width.
C
C     /LOL/ (16 words): LOL(16)
C       Default/preset page geometry copied into FORMA by NUSTA
C       (initialized by GOSTAS to 64,66,5,56,3,3,60,3 x2, or by
C       STANDA to 84,70,11,67,6,6,60,4 x2 for Format A).
C
C     /PUFOR/ (7 words): PUFOR(7)
C       Snapshot of active page geometry taken by BEGPG:
C       (1..6)=PAGE(1..6), (7)=IS2 (sheet left text column, used by
C       VIAPUZ to center running headers/footers).
C
C     --- 2. TOP-LEVEL BLOCK & MODE CONTROL ---
C
C     /BLO/ (1): current block index in SCHEMA (1=*HCH, 2=*IPO,
C       3=*NOT, 4=*RED, 5=*SUB, 6=*END, 7=*REP, 8=*STA, 9=*TUR).
C     /FOP/ (1): previous page-format class in SCHEMA (0=initial,
C       1=wide diagram *HCH/*IPO, 2=narrow framed *NOT/*SUB, 3=*RED).
C     /GOT/ (1): count of non-*RED blocks since start/*RED (1 emits
C       initial *RG*RU / omits leading *P).
C     /FIN/ (1): end-of-block flag (10=flush final page on *E, 1=done).
C     /RPT/ (1): sheet copy count from *REP n (1..10, used in ENDPG).
C     /RUSIS/ (1): input source flag (0=punched cards, 1=internal EGO2
C       card queue produced by generating overlays).
C     /NUSTA/ (1): GETSTR queue-reader state (10=reading EGO2, 0=reset).
C     /STANN/ (1): global Format-A switch set to 10 by top-level *STA.
C     /ARPI/ (1): 10 while processing first card (NUSTA/FIRCAR) so
C       STANDA avoids flushing a non-existent previous page.
C
C     /REGIM/ (16 words): REGIM(16) - active *RED formatting modes:
C       (1)  page layout: 1=normal 2-up (64 cols/page), 10=wide/Format A
C       (2)  line spacing: 1=single, n+1=*nRL (n blank lines between)
C       (3)  letter spacing: 1=normal, n+1=*nRC (n spaces per char)
C       (4)  (reserved/unused in BEGPG)
C       (5)  page numbering: 1=on, 0=off (*NN)
C       (6)  running title flag in BEGPG (1=off)
C       (7)  text mode: 1=formatted *RED, 0=verbatim *MF listing
C       (8)  page frame: 1=no frame, 0=draw frame (*RG)
C       (9)  *MCS active: 1=default margins, 0=custom *MCS margins
C       (10) *MCP active: 1=default page size, 10=custom *MCP active
C       (11) deferred *nN page-number override: 0=apply NUST(10) next
C       (12) word wrap/justify: 1=on (*RT), 0=char-wrap only (*OLR)
C       (13..16) unused.
C
C     /NUST/ (10 words): NUST(10) - formatting counters & parameters:
C       (1)  initialized flag (10=NUSTA has initialized document)
C       (2)  inside table flag (1=formatting *ST/*SL cell, 0=normal)
C       (3)  remaining line count for *nMCS
C       (4)  original n for *nMCS (0=until cancelled)
C       (5)  literal/no-letter-spacing flag (10 inside *H/*D/*K)
C       (6)  *MCP custom page width
C       (7)  *MCP custom page height
C       (8)  remaining page count for *nMCP (0=until cancelled)
C       (9)  table page-advance counter (pages spanned by current row)
C       (10) pending page number set by *nN (applied in ENDPG).
C
C     /STAND/ (6 words): ST1, ST2, ST3(2), ST4(2) - ESKD Format A &
C       running headers/footers (*STA/*STO/*STP/*STG/*STN):
C       ST1: 10=Format A active, 1=reverting to normal, 0=normal.
C       ST2: remaining pages in Format A (0=until *STO).
C       ST3(1..2): 10=active header (*STP) / footer (*STG), 0=off.
C       ST4(1..2): remaining page count for header / footer (<0=all).
C     /TEKST/ (50 words): TEKST(24,2), IT1(2)
C       Stored text and character length of *STP header (1) and *STG
C       footer (2), printed by VIAPUZ.
C     /COMTIT/ (13 words): COMTIT(12), IC1
C       Running title text and length (used in BEGPG/SPAUD).
C     /MEDIUM/ (1): 10=*MD centered line (no extra blank lines), 0=*T.
C     /HED/ (2): H1, H2 - heading state for HEADIN (H2=1 full page,
C       H2=2 subheading; H1=10 while active).
C
C     --- 3. WORD-WRAP & JUSTIFICATION ---
C
C     /DDR/ (1): current read cursor in INS during DOUBLE/TAMPYK.
C     /DAR/ (25 words): DAR(24), ID1
C       Carry-over partial word ("darbinis" buffer) split off the end
C       of a justified line by TAMTXT and prepended by BEGSTR.
C     /RAI/ (2 words): R1, R2
C       R1: column of first non-blank character in STR (set by TARPOZ).
C       R2: start column for gap scan in STR (updated by BEGSTR/SPAUD).
C     /BEN/ (15 words): B1, B2, B3, B4(10), B5, B6
C       Inter-word gap table built by TARPOZ and consumed by TAMTXT
C       and ONESTR: B1=REGIM(3), B2=trailing blanks, B3=gap count,
C       B4(10)=packed 1-byte gap positions, B5=1 if line ends on space,
C       B6=6H      if next input char is blank (set by TAMPYK).
C
C     --- 4. MACROS (*nM=...$ / *nM) ---
C
C     /MKR/ (502 words): MKR(500), M1, M2
C       Macro text storage (up to 3000 chars): M1=used char count,
C       M2=number of defined macros.
C     /RMK/ (250 words): RMK(250)
C       Macro directory: 2-byte end-offset per macro number (1..750).
C     /NRM/ (1): current macro number being defined or expanded.
C     /STV/ (1): 1 once READMK has initialized MKR/RMK.
C     /VIE/ (2): V1, V2 - start and end char offsets in MKR returned
C       by WRIMAK for macro expansion.
C     /RAK/ (1): 10 while SPAUD is expanding a macro from INS copy.
C
C     --- 5. TABLES (*ST / *SL) ---
C
C     /LNT/ (1): table kind ("lentele"): 0=*ST (unruled columns),
C       1=*SL (ruled grid with vertical/horizontal lines).
C     /NRD/ (25 words): NRD(24), NRD2
C       Column boundary positions packed 1 byte per position by TOKREZ;
C       NRD2 = number of columns (*ST: pairs/2; *SL: rule count).
C     /TAB/ (5 words): TB1, TB2, TB3, TB4, TB5
C       Active cell state: TB1=column index (1..NRD2), TB2/TB3=indices
C       in NRD of left/right column bounds, TB4=1 if cell continues on
C       next card, TB5=10 while continuing a multi-card cell.
C     /TXT/ (4 words): T1, T2, T3, T4
C       Segment parsed by ANATXT: T1=next cell number (0 if none),
C       T2..T3=start/end cols of current cell text in INS, T4=1 on '$'
C       end-of-table (10 when table finished; also 10 in SCHEMA/ENDPG
C       to force final sheet flush).
C     /LRE/ (20 words): LRE(20)
C       Cell border suppression flags set by COMANN for *SL tables:
C       LRE(3)=*NU (no top), LRE(4)=*ND (no bottom), LRE(5)=*NL (no
C       left), LRE(6)=*NR (no right).
C     /LYG/ (6 words): L1, L2, L3(4)
C       Row vertical alignment ("lygis" = level): L1=row top line,
C       L2=deepest line reached in current row, L3(1)/L3(2)=start/max
C       overflow sheet index (0..2), L3(3)/L3(4)=start/max sheet half
C       (0=left, 1=right) in 2-up mode.
C     /SEK/ (4 words): SEK(4)
C       Current cell grid position: SEK(1)=1 if first row (top rule),
C       SEK(2)=1 if first col (left rule), SEK(3)=current half (0/1),
C       SEK(4)=current overflow sheet index (0=E1, 1=E2, 2=E3).
C     /DYD/ (3 words): D1, D2, D3
C       Row height/page span: D1=pages spanned by current cell (from
C       SEKDYD), D2=max page number ND2 in row, D3=max NUST(9) in row.
C     /NDABL/ (2 words): NL1, NL2
C       Saved ND1, ND2 at table start (restored after table flush).
C     /STL/ (2 words): ST1, ST2 - saved IS2, IS3 at table start.
C     /SLY/ (2 words): SL1, SL2 - SL1=10 during row-final rule drawing
C       in SEKGIR; SL2=current table row counter (1-based).
C     /ATV/ (2 words): ATV1, ATV2 - bitmask of columns already filled
C       in current row (ATV1), and 1 if target col already set (ATV2).
C     /SUT/ (2 words): SUT1, SUT2 - bitmasks of horizontal (SUT1) and
C       vertical (SUT2) cell borders already drawn/suppressed in row.
C     /INF/ (3 words): INF1, INF2, INF3 - bitmask word, 1-based bit
C       index, and prior bit value passed to/from RWINF.
C     /ADR/ (4 words): A1, A2, A3, A4 - cell box coordinates in sheet
C       image computed by ADRSEK: A1/A2=top/bottom line word offsets,
C       A3/A4=left/right column indices.
C     /SEP/ (6 words): S1..S6 - border segment parameters for WRREM:
C       S1=side (1=top,2=bottom,3=left,4=right), S2..S3=start..end pos,
C       S4=stride (1 horiz, 132 vert), S5=row word offset, S6=glyph.
C     /APJ/ (1): 10 when BEGPG is called only to draw frame/header onto
C       an already populated table sheet without clearing E1.
C     /PAP/ (1): 10 once RASTXT has saved pre-table state for a table.
C     /PLN/ (1): page-overflow counter within current table row.
C     /PUS/ (1): target sheet half (0=left, 1=right) for WTBACK.
C
C     --- 6. CARD GENERATOR & *HCH / *IPO DIAGRAM MODES ---
C
C     /KORT/ (15 words): KORT(14), IK
C       Staging 84-char *RED card ("kortele") filled by WRIKOR and
C       flushed into EGO2 by ENDKOR; IK = next column (1..85).
C     /KOMA/ (8 words): K1(2), K2(5), K3
C       Constant command character strings initialized by START:
C       K1='1234567890  ', K2(1)='SLFGC/', K3='*)$(I-' (diagram syntax).
C     /WHO/ (2 words): W1, W2
C       Start byte (5 or 6) and digit count (2 or 1) returned by HOWSMB
C       for formatting 1- or 2-digit integers into WRIKOR.
C     /NUM/ (4 words): NUM(2), IN1, IN2
C       Node number string right-aligned in NUM(1..2) (length IN1) and
C       child count IN2 parsed by READNB for *HCH and *IPO.
C     /NBR/ (1): 1 in IPONUM so READNB reads only node number (no IN2).
C     /NUNU/ (1): initialized to 1 in START (unused).
C     /ONE/ (3 words): O1, O2, O3
C       Top-box geometry in *HCH: O1=left col, O2=width, O3=height.
C     /CEN/ (1): horizontal center column of top box in *HCH.
C     /VER/ (5 words): VER(4), IV
C       Packed 2-byte center columns of the IV child boxes in *HCH
C       computed by VERTIK for WRIVER and TWOPLA.
C
C     --- 7. *NOT (STRUCTURED PSEUDOCODE) MODE ---
C
C     /TYPE/ (14 words): T1, T2(10), T3, T4, T5
C       Token classified by WHATYP: T1=class (0=text, 1=block keyword
C       DO/WHILE/IF/CASE/PERFORM/BEGIN, 2=THEN/ELSE, 3=END, 4='$',
C       5=CASE label 'n.'), T2=token text, T3=1 if DO, T4=1 if WHILE,
C       T5=token length in chars.
C     /NOTF/ (3 words): NF1, NF2, NF3
C       Indentation state in NOTFOR/TARNYB: NF1=keyword column,
C       NF2=body left margin, NF3=body width.
C     /SAL/ (1): context flag in *NOT (10=inside DO/DO WHILE expecting
C       '$' terminator; 20=inside CASE expecting 'n.' branch labels).
C
C     --- 8. *SUB (SUBROUTINE PASSPORT) MODE ---
C
C     /COMCON/ (21 words): C(20), LCON
C       Section header prefixes '0='..'11=' in C(1..12), end marker
C       '$$' in C(20), and card word length LCON=14 (set by PAPAPR).
C
C     --- 9. TABLE OF CONTENTS & CHARACTER RECODING (AUXILIARY) ---
C
C     /FOR/ (8 words): F1..F8 - TOC page count, current line, left col,
C       top/bottom lines, width, dot-fill end col, bottom margin.
C     /JAU/ (2 words): J1, J2 - J1=10 once TOC initialized; J2=REGIM(1).
C     /NEW/ (1), /NEWST/ (24), /REG/ (1), /IMA/ (5,36) - character
C       recoding tables used by KODKOD / SCAKOD (5 code pages x 144).
C=======================================================================
      subroutine SCHEMA
      integer BLO, RUSIS, INS, INS1, INS2, INS3, NUSTA
      integer EGO1, EGO2, EGO3, EGO4, NDAB1, NDAB2, NDAB3
      integer TXT1, TXT2, PAGE, STR1, STR2, STAND1, STAND2
      integer STANN, STV, MKR1, MKR2, MKR3, SCAN1, SCAN2, SCAN3
      integer NUST, REGIM, FOP, RPT, GOT, FIN, TURON, TURN, TURT, J1, J2
      integer IG(14), M1(12), M2(12), M3(9), T1(4), T2(2)
      integer BL, S1, S2
      dimension IV43(1)
      common /BLO/ BLO
      common /RUSIS/ RUSIS
      common /INS/ INS(24), INS1, INS2, INS3
      common /NUSTA/ NUSTA
      common /EGO/ EGO1(7200), EGO2(1400), EGO3, EGO4(4800)
      common /NDAB/ NDAB1, NDAB2, NDAB3(2)
      common /TXT/ TXT1(3), TXT2
      common /PAGE/ PAGE(6)
      common /STR/ STR1(24), STR2(3)
      common /STAND/ STAND1, STAND2(5)
      common /STANN/ STANN
      common /STV/ STV
      common /MKR/ MKR1(500), MKR2, MKR3
      common /SCANER/ SCAN1, SCAN2, SCAN3
      common /NUST/ NUST(10)
      common /REGIM/ REGIM(16)
      common /FOP/ FOP
      common /RPT/ RPT
      common /GOT/ GOT
      common /FIN/ FIN
      common /TUR/ TURON, TURN, TURT(4)
      common /JAU/ J1, J2
      data BL, S1, S2 /6H      , 6H*0STA , 6H*RG*RU/
      data M1 /34,61,33,3,60,3,8,67,4,6,60,4/
      data M2 /17,95,16,16,35,15,12,104,12,15,40,15/
      data T1 /6H*0MCP1,6H02 41 ,6H*0MCP1,6H12 48 /
      data T2 /6H*0MCP6,6H8 66  /
      data M3 /6H*HCH  ,6H*IPO  ,6H*NOT  ,6H*RED  ,
     1         6H*SUB  ,6H*END  ,6H*REP  ,6H*STA  ,6H*TUR  /
      data BL /6H      /
C     --- Initialize global mode flags and card buffers ---
      do 10 I = 1, 16
      REGIM(I) = 1
   10 continue
      REGIM(1) = 10
      do 20 J = 1, 24
      INS(J) = BL
   20 continue
      FOP = 0
      TURON = 0
      RPT = 0
      K33 = 0
      SCAN1 = 1
      INS3 = 0
      RUSIS = 0
      GOT = 0
      call START
C     --- Main loop: read next top-level block directive ---
   30 GOT = GOT + 1
      K34 = 0
      if (SCAN1 .lt. INS3) go to 40
      call GETSTR(IG)
      SCAN1 = INS2
   40 call SCAN
      if (SCAN2 .eq. 8 .and. SCAN1 .le. INS3) go to 40
      K35 = BL
      BLO = 0
      call RNSYMB(INS, SCAN1 - 1, K35, 1, 4)
      do 50 I = 1, 9
      BLO = BLO + 1
      if (K35 .eq. M3(I)) go to 60
   50 continue
      call KLAIDA(100)
C     --- Handle *STA (Format A switch) and *REP n (copy count) ---
   60 SCAN1 = SCAN1 + 3
      if (BLO .ne. 9) go to 62
      TURON = 10
      J1 = 0
      TURN = 0
      do 61 I = 1, 4
      TURT(I) = BL
   61 continue
   63 if (SCAN1 .ge. INS3) go to 66
      K = 0
      call RSYMB(INS, SCAN1, K, 6)
      if (K .ne. 32) go to 64
      SCAN1 = SCAN1 + 1
      go to 63
   64 TURN = INS3 - SCAN1
      if (TURN .gt. 24) TURN = 24
      call RNSYMB(INS, SCAN1, TURT, 1, TURN)
      SCAN1 = INS3
   66 GOT = GOT - 1
      go to 30
   62 if (BLO .ne. 8) go to 70
      STANN = 10
      GOT = GOT - 1
      go to 30
   70 if (BLO .ne. 7) go to 90
      K36 = BL
   75 if (SCAN1 .ge. INS3) go to 85
      call SCAN
      if (SCAN2 .eq. 8) go to 75
      if (SCAN2 .ne. 19) go to 85
      K37 = SCAN1 - 1
      call SYTINT(INS, K37, K33)
      SCAN1 = K37
      if (K33 .gt. 10) K33 = 10
      RPT = K33
      SCAN1 = SCAN1 + 1
   85 SCAN1 = SCAN1 - 1
      GOT = GOT - 1
      go to 30
C     --- Configure page format (*MCP / *STA / *RG*RU) before block ---
   90 if (FOP .ne. 3 .or. BLO .eq. 4) go to 100
      call GOSTAS
      NUST(1) = 0
  100 if (BLO .eq. 4) GOT = 0
      if (BLO .eq. 4 .or. BLO .eq. 6) go to 170
      if (FOP .ne. 3) go to 110
      K40 = PAGE(4) + PAGE(5)
      if (NDAB1 .lt. K40) call TOPAGE
      TXT2 = 10
      call ENDPG
      TXT2 = 0
  110 if (GOT .eq. 1) call WRIKOR(S2, 1, 6)
      if (BLO .eq. 3 .or. BLO .eq. 5) go to 140
      if (FOP .eq. 1) go to 170
      STAND1 = 0
      K41 = 1
      if (STANN .eq. 10) K41 = 13
      call WRIKOR(T1, K41, 11)
      K41 = K41 / 2
      FOP = 1
      do 130 I = 1, 6
      K42 = I + K41
      PAGE(I) = M2(K42)
  130 continue
      go to 170
  140 if (FOP .eq. 2 .and. BLO .ne. 5) go to 170
      K41 = 0
      if (STANN .ne. 10) go to 145
      call WRIKOR(S1, 1, 5)
      K41 = 6
      go to 150
  145 call WRIKOR(T2, 1, 12)
  150 if (BLO .ne. 5) go to 155
      if (FOP .eq. 0 .or. FOP .eq. 3) go to 155
      call WRIKOR(T1, 1, 1)
      call WRIKOR(T1, 5, 1)
  155 call ENDKOR
      FOP = 2
      do 160 I = 1, 6
      K42 = I + K41
      PAGE(I) = M1(K42)
  160 continue
C     --- Dispatch block: 1=*HCH 2=*IPO 3=*NOT 4=*RED 5=*SUB 6=*END ---
  170 go to (171, 172, 173, 174, 175, 176), BLO
  171 call LOADGO(6HWRITEH)
      SCAN1 = INS3 + 1
      go to 180
  172 call LOADGO(6HWRIIPO)
      go to 180
  173 call LOADGO(6HNOTFOR)
      go to 180
  174 if (FOP .eq. 3) go to 1745
      NUST(1) = 0
      REGIM(1) = 0
      REGIM(10) = 1
      call GOSTAS
      if (FOP .eq. 0 .or. FOP .eq. 3) go to 1745
      call ENDPG
      do 1742 I = 1, 2400
      EGO1(I) = BL
 1742 continue
 1745 call REDTXT
      go to 185
  175 STV = 0
      MKR3 = 0
      call LOADGO(6HPAPAPR)
      STV = 0
      REGIM(9) = 1
      MKR3 = 0
      go to 185
  176 call WRIKOR(M3, 31, 2)
      call ENDKOR
      NUST(1) = 10
      K34 = 10
      FIN = 10
C     --- Feed generated *RED cards in EGO2 through SPAUD, then clear --
  180 RUSIS = 1
  182 call SPAUD(IG, IV43)
      if (EGO3 .ne. 0) go to 182
      do 185 I = 1, 1400
      EGO2(I) = BL
  185 continue
      NUSTA = 0
      RUSIS = 0
      REGIM(9) = 1
      if (BLO .ne. 4) go to 190
      FOP = 3
  190 if (K34 .ne. 10) go to 30
      if (TURON .eq. 10 .and. J1 .eq. 10) call ENDTUR
      return
      end
