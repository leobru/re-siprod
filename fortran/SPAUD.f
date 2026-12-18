C=======================================================================
C     SPAUD - Core *RED text formatter and command dispatcher
C             (Lithuanian "spausdinti" = to print).
C
C     Processes one input card (or macro/table-cell slice in /INS/),
C     emitting plain text via DOUBLE and dispatching '*' control
C     sequences *[n]K[...] via computed GO TO on SCAN2 (1..20):
C       1=*nFc  2=*T   3=*nS/*ST/*SL  4=*n/  5=*nG  6=*nP  7=**/*E
C       8=*spc  9=*nCc 10=*nH  11=*D  12=*nN/*NN/*NL..  13=*OLR/*ORU
C       14=*n(  15=*MCS/*MCP/*MF/*MD/*nM  16=*RG/*RC/*RL/*RU/*RF/*RT
C       17=*E   18=*Kn 19=digit prefix  20=*MF (verbatim listing mode).
C     When REGIM(7).ne.1, handles verbatim *MF program listing lines
C     until a '///' card restores formatted mode.
C
C     Parameters:
C       ARG1 - dummy buffer passed through to GETSTR.
C       ARG2 - unused dummy parameter.
C     Side effects:
C       Updates /INS/, /SCANER/, /STR/, /EGO/, /NDAB/, /PAGE/, /FORMA/,
C       /REGIM/, /NUST/, /STAND/, /MKR/, /RAK/, /FIN/, /NRD/, /LNT/.
C       Calls KLAIDA with codes 10, 20, 30, 40, 60, 62, 80, 202.
C=======================================================================
      subroutine SPAUD(ARG1, ARG2)
      integer ARG1, ARG2
      integer FIN, FORMA, REGIM, NDAB1, NDAB2, NDAB3
      integer COMTIT, COMT2, PAGE1, PAGE2, PAGE3, PAGE4, PAGE5, PAGE6
      integer INS, INS1, INS2, INS3, NUST, NRD, NRD2, RAI1, RAI2, ARPI
      integer STAND1, STAND2, STAND3, STAND4, RUSIS, MKR1, MKR2, RAK
      integer DAR, DAR2, MEDIUM, NRM, VIE1, VIE2, LNT
      integer EGO1, EGO2, EGO3, EGO4, SCAN1, SCAN2, SCAN3
      integer STR, STR1, STR2, STR3
      integer PAR, SIM, DL
      integer D1, D2, D3, D4, D5, U1, U2, U3, U4, U5, U6
      integer M1(16), M1D(9), M2(3), M2D(2), M3(30), M4(24)
      equivalence (M1(1), M1D(1)), (M2(1), M2D(1))
      common /FIN/ FIN
      common /FORMA/ FORMA(16)
      common /REGIM/ REGIM(16)
      common /NDAB/ NDAB1, NDAB2, NDAB3(2)
      common /COMTIT/ COMTIT(12), COMT2
      common /PAGE/ PAGE1, PAGE2, PAGE3, PAGE4, PAGE5, PAGE6
      common /INS/ INS(24), INS1, INS2, INS3
      common /NUST/ NUST(10)
      common /NRD/ NRD(24), NRD2
      common /RAI/ RAI1, RAI2
      common /ARPI/ ARPI
      common /STAND/ STAND1, STAND2, STAND3(2), STAND4(2)
      common /RUSIS/ RUSIS
      common /MKR/ MKR1(500), MKR2(2)
      common /RAK/ RAK
      common /DAR/ DAR(24), DAR2
      common /MEDIUM/ MEDIUM
      common /NRM/ NRM
      common /VIE/ VIE1, VIE2
      common /LNT/ LNT
      common /EGO/ EGO1(2400), EGO2(2400), EGO3(2400), EGO4(6201)
      common /SCANER/ SCAN1, SCAN2, SCAN3
      common /STR/ STR(24), STR1, STR2, STR3
      data D1, D2, D3, D4, D5
     1 /6H******, 6H///   , 6HEND   , 6H      , 6H111111/
      data U1, U2, U3, U4, U5, U6 /0, 1, 1, 0, 0, 0/
      data M1D /0, 1, 1, 1, 0, 1, 1, 1, 1/
      data M2D /6HBSCPNT, 6HF     /
      if (FIN .ne. 10) FIN = 0
      if (NUST(2) .eq. 1) go to 10
      if (NUST(1) .eq. 10) go to 5
      ARPI = 10
      STAND2 = 0
      STAND3(1) = 0
      STAND3(2) = 0
      STAND4(1) = 0
      STAND4(2) = 0
      DAR2 = 0
      call NUSTA
      NUST(1) = 10
      ARPI = 0
      PAR = 1
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      INS1 = SCAN1
      if (SCAN1 .lt. INS3) go to 15
    5 if (REGIM(7) .ne. 1) go to 300
      SCAN1 = 1
      if (NUST(1) .ne. 10) call NUSTA
      call GETSTR(ARG1)
   10 PAR = 1
      SCAN1 = INS2
      INS1 = INS2
   15 if (STR1 .le. STR3) go to 20
      I36 = NDAB2
      call ENDSTR
      if (NDAB2 .eq. I36) call BEGSTR
   20 if (REGIM(8) .eq. 0) go to 30
      call SCAN
      if (SCAN2 .ne. 7) go to 35
   25 go to (40, 50, 60, 80, 90, 100, 110, 120, 130, 140,
     1 150, 160, 170, 180, 190, 200, 210, 220, 230, 240), SCAN2
   30 INS1 = SCAN1
      if (SCAN1 .gt. INS3) go to 38
   35 call SCAN
      if (SCAN2 .eq. 7) go to 39
      if (SCAN2 .ne. 25) go to 37
      if (I37 .ne. 10) go to 37
      I40 = I40 - 1
      I41 = INS1
      I42 = SCAN1 - 2
      call DOUBLE(I41, I42)
      if (I40 .eq. 0) go to 36
      SCAN1 = I43
      go to 30
   36 I37 = 0
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      INS1 = SCAN1
   37 if (SCAN1 .le. INS3) go to 35
      I41 = INS1
      I42 = INS3
      call DOUBLE(I41, I42)
   38 if (RAK .eq. 10) go to 198
      return
   39 I44 = SCAN1 - 1
      if (I44 .eq. INS1) go to 395
      I41 = INS1
      I42 = I44 - 1
      call DOUBLE(I41, I42)
  395 call SCAN
      if (SCAN2 .eq. 20) call KLAIDA(10)
      if (SCAN2 .eq. 21) call KLAIDA(10)
      if (SCAN2 .eq. 7) call KLAIDA(10)
      if (SCAN2 .eq. 25) call KLAIDA(10)
      PAR = 1
      go to (40, 50, 60, 80, 90, 100, 109, 120, 130, 140,
     1 150, 160, 170, 180, 190, 200, 210, 220, 230, 240), SCAN2
C     --- 1 (*nFc): fill rest of line and n-1 more lines with char c ---
   40 call RSYMB(INS, SCAN1, SIM, 6)
      INS1 = SCAN1 + 1
      do 45 I45 = 1, PAR
      call FILLS(SIM)
   45 continue
      SCAN1 = SCAN1 + 1
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      go to 30
C     --- 2 (*T): centered title followed by 2 blank lines ---
   50 INS1 = SCAN1
      call TITLE
      go to 38
C     --- 3 (*nS / *ST / *SL / *STA..): paragraph, stamp, or table ---
   60 call SCAN
      if (SCAN2 .eq. 2) go to 65
      if (SCAN2 .eq. 21) go to 75
      SCAN1 = SCAN1 - 1
      call NEWSTR
      PAR = PAR - 1
      if (PAR .gt. 0) go to 60
      if (SCAN1 .eq. INS3) SCAN1 = INS3 + 1
      go to 30
   65 I46 = SCAN1
      call STAATP(PAR)
      if (I46 .ne. SCAN1) go to 30
      LNT = 0
   70 if (NUST(2) .eq. 1) call KLAIDA(60)
      call TOKREZ(NRD, I47)
      NRD2 = I47
      if (LNT .eq. 1) go to 72
      NRD2 = I47 / 2
      if (NRD2 * 2 .ne. I47) call KLAIDA(62)
   72 call SEGTAB
      go to 30
   75 LNT = 1
      go to 70
C     --- 4 (*n/): line break and n-1 blank lines ---
   80 if (STR1 .eq. STR2) go to 85
   82 I36 = NDAB2
      call ENDSTR
      if (NDAB2 .eq. I36) call BEGSTR
   85 PAR = PAR - 1
      if (PAR .gt. 0) go to 82
      if (SCAN1 .eq. INS3) SCAN1 = INS3 + 1
      go to 30
C     --- 5 (*nG): advance cursor to column n of text area ---
   90 I50 = STR2 + PAR - 1
      if (I50 .le. STR1) go to 95
      RAI2 = I50
      STR1 = I50
      if (I50 .le. STR3) go to 95
      I36 = NDAB2
      call ENDSTR
      if (NDAB2 .eq. I36) call BEGSTR
   95 if (SCAN1 .eq. INS3) SCAN1 = INS3 + 1
      go to 30
C     --- 6 (*nP): force n page breaks ---
  100 call ENDPG
      call BEGPG
      PAR = PAR - 1
      if (PAR .gt. 0) go to 100
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      go to 30
C     --- 7 (**): literal '*' or re-scan after leading '*' ---
  109 INS1 = SCAN1 - 2
      go to 35
  110 call SCAN
      if (SCAN2 .eq. 20) call KLAIDA(10)
      if (SCAN2 .eq. 21) call KLAIDA(10)
      if (SCAN2 .eq. 7) call KLAIDA(10)
      if (SCAN2 .eq. 25) call KLAIDA(10)
      go to 25
C     --- 8 (*space): ignore bare '*' before space ---
  120 SCAN1 = SCAN1 - 1
      go to 30
C     --- 9 (*nCc): repeat next character n times ---
  130 call RSYMB(INS, SCAN1, SIM, 6)
      SCAN1 = SCAN1 + 1
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      call FILL(PAR, SIM)
      go to 30
C     --- 10 (*nH): output next n characters verbatim ---
  140 NUST(5) = 10
      I51 = SCAN1
      I52 = SCAN1 + PAR - 1
      call DOUBLE(I51, I52)
      NUST(5) = 0
      SCAN1 = I52 + 1
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      go to 30
C     --- 11 (*D): output remainder of card verbatim ---
  150 NUST(5) = 10
      I51 = SCAN1
      I52 = INS3
      call DOUBLE(I51, I52)
      NUST(5) = 0
      return
C     --- 12 (*nN / *NN / *NL/*NR/*NU/*ND): page num or table rules ---
  160 call SCAN
      if (SCAN2 .eq. 8 .or. SCAN2 .eq. 12) go to 162
      call COMANN
      go to 166
  162 if (SCAN2 .ne. 12) go to 164
      REGIM(5) = 0
      go to 166
  164 REGIM(11) = 0
      NUST(10) = PAR - 1
      REGIM(5) = 1
  166 if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      go to 30
C     --- 13 (*OLR / *ORU): disable word-wrap or exit wide format ---
  170 call SCAN
      if (SCAN2 .ne. 21) go to 172
      call SCAN
      if (SCAN2 .ne. 16) call KLAIDA(10)
      REGIM(12) = 0
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      go to 30
  172 if (SCAN2 .ne. 16) call KLAIDA(10)
      call SCAN
      if (SCAN2 .ne. 23) call KLAIDA(10)
      if (REGIM(1) .eq. 1) go to 30
      call ENDPG
      do 174 I53 = 1, 2400
      EGO1(I53) = D4
  174 continue
      REGIM(1) = 1
      I54 = NUST(1)
      call NUSTA
      if (I54 .eq. 10) call BEGPG
      go to 30
C     --- Unreachable legacy option-lookup block (M1/M2/M3) ---
  176 I55 = D4
      I56 = SCAN1 - 1
      I57 = D4
      call RSYMB(INS, SCAN1, I55, 6)
      do 178 I60 = 1, 12
      call RSYMB(M2, I60, I57, 6)
      if (I55 .ne. I57) go to 178
  177 M3(I60) = M1(I60)
      go to 179
  178 continue
      I61 = 202
      go to 390
  179 go to 30
C     --- 14 (*n(text) / *nWtext)): begin n-times group repeat ---
  180 I43 = SCAN1
      I40 = PAR
      I37 = 10
      go to 30
C     --- Unreachable legacy tail of option-lookup block ---
      I62 = 1
      go to 176
      if (I62 .eq. 1) go to 177
      M3(I60) = PAR + M1(I60)
      if (I60 .ne. 6) go to 189
      COMT2 = INS3 - SCAN1
      call RNSYMB(INS, SCAN1, COMTIT, 1, COMT2)
  189 return
C     --- 15 (*MCS / *MCP / *MF / *MD / *nM= / *nM): margin/macro ---
  190 call SCAN
      if (SCAN2 .ne. 9) go to 195
      call SCAN
      if (SCAN2 .ne. 3) go to 193
      REGIM(9) = 0
      NUST(3) = PAR
      NUST(4) = NUST(3)
      I63 = 0
  191 call SCAN
      if (SCAN2 .ne. 19) call KLAIDA(20)
      I64 = SCAN1 - 1
      call SYTINT(INS, I64, PAR)
      SCAN1 = I64 + 1
      I63 = I63 + 1
      if (I63 .ne. 1) go to 192
      FORMA(11) = PAR + PAGE1 - 1
      go to 191
  192 FORMA(12) = PAR
      if (FORMA(11) + FORMA(12) .gt. PAGE1 + PAGE2) call KLAIDA(30)
      SCAN1 = I64
      I65 = FORMA(11) + 1
      I66 = NDAB2 / 2
      if (I66 * 2 .eq. NDAB2 .and. REGIM(1) .eq. 1) I65 = I65 + 64
      if (STR1 .ne. STR2) go to 1922
      STR1 = I65
      STR2 = I65
      NUST(3) = NUST(3) - 1
      go to 1925
 1922 if (FORMA(11) .eq. PAGE1) NUST(3) = NUST(3) - 1
 1925 I67 = I65 + FORMA(12) - 1
      if (STR1 .le. I67) STR3 = I67
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      go to 30
  193 if (SCAN2 .ne. 6) call KLAIDA(10)
      if (NUST(2) .eq. 1) call KLAIDA(60)
      REGIM(10) = 10
      NUST(8) = PAR
      if (NUST(8) .ne. 0) NUST(8) = NUST(8) + 1
      I63 = 0
 1935 call SCAN
      if (SCAN2 .ne. 19) call KLAIDA(20)
      I64 = SCAN1 - 1
      call SYTINT(INS, I64, PAR)
      SCAN1 = I64 + 1
      I63 = I63 + 1
      if (I63 .ne. 1) go to 194
      NUST(6) = PAR
      go to 1935
  194 NUST(7) = PAR
      I70 = PAGE1 + PAGE2 + PAGE3
      I71 = PAGE4 + PAGE5 + PAGE6
      if (NUST(6) .gt. I70 .or. NUST(7) .gt. I71) call KLAIDA(40)
      SCAN1 = I64
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      go to 30
  195 if (SCAN2 .ne. 1) go to 1955
      go to 240
 1955 if (SCAN2 .eq. 11) go to 199
      NRM = PAR
      I72 = D4
      call RSYMB(INS, SCAN1 - 1, I72, 6)
      if (I72 .ne. 6H     =) go to 196
      call READMK
      if (SCAN1 .eq. INS3) SCAN1 = INS3 + 1
      go to 30
  196 do 197 I73 = 1, 24
      M4(I73) = INS(I73)
      INS(I73) = D4
  197 continue
      I74 = SCAN1 - 1
      I75 = INS2
      I76 = INS3
      call WRIMAK
      INS2 = 1
      INS3 = VIE2 - VIE1 + 2
      SCAN1 = INS2
      I77 = INS3 - INS2
      call RNSYMB(MKR1, VIE1, INS, INS2, I77)
      RAK = 10
      go to 30
  198 SCAN1 = I74
      INS2 = I75
      INS3 = I76
      do 1985 I100 = 1, 24
 1985 INS(I100) = M4(I100)
      RAK = 0
      if (NUST(2) .eq. 1) return
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      go to 30
  199 INS1 = SCAN1
      MEDIUM = 10
      call TITLE
      MEDIUM = 0
      SCAN1 = INS3 + 1
      go to 38
C     --- 16 (*RG / *nRC / *nRL / *RU / *nRFc / *RT): layout modes ---
  200 call SCAN
      if (SCAN2 .ne. 5) go to 201
      REGIM(8) = 0
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      go to 30
  201 if (SCAN2 .ne. 9) go to 202
      REGIM(3) = PAR + 1
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      go to 30
  202 if (SCAN2 .ne. 21) go to 203
      REGIM(2) = PAR + 1
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      go to 30
  203 if (SCAN2 .ne. 23) go to 204
      if (REGIM(1) .eq. 10) go to 30
      I101 = NDAB2 / 2
      if (I101 * 2 .eq. NDAB2) go to 2035
      call ENDPG
      call BEGPG
 2035 call ENDPG
      I102 = NUST(1)
      REGIM(1) = 10
      call NUSTA
      if (I102 .eq. 10) call BEGPG
      go to 30
  204 if (SCAN2 .ne. 1) go to 206
      PAR = PAR + STR2 - 1
      if (PAR .gt. STR3) call KLAIDA(80)
      if (PAR .lt. STR1) go to 205
      I103 = PAR - STR1 + 1
      I104 = 0
      call RSYMB(INS, SCAN1, I104, 6)
      call FILL(I103, I104)
  205 SCAN1 = SCAN1 + 1
      INS1 = SCAN1
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      go to 30
  206 if (SCAN2 .ne. 2) call KLAIDA(10)
      REGIM(12) = 1
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      go to 30
C     --- 17 (*E): end of *RED block (flush sheet if FIN=10) ---
  210 STAND1 = 0
      if (RUSIS .eq. 1) FIN = 10
      if (FIN .ne. 10) go to 215
      I105 = NDAB2 / 2
      if (I105 * 2 .eq. NDAB2 .or. REGIM(1) .eq. 10) go to 214
      call ENDPG
      call BEGPG
  214 call ENDPG
  215 FIN = 1
      return
C     --- 18 (*mKnc): repeat m-char slice n/m times + remainder ---
  220 NUST(5) = 10
      DL = PAR
      call SCAN
      if (SCAN2 .ne. 19) go to 30
      I64 = SCAN1 - 1
      call SYTINT(INS, I64, PAR)
      SCAN1 = I64
      I106 = PAR / DL
      I107 = -I106 * DL + PAR
      I110 = SCAN1 + DL - 1
  222 if (I106) 225, 225, 223
  223 call DOUBLE(SCAN1, I110)
      I106 = I106 - 1
      go to 222
  225 call DOUBLE(SCAN1, SCAN1 + I107 - 1)
      SCAN1 = I110 + 1
      if (SCAN1 .eq. INS3) SCAN1 = SCAN1 + 1
      NUST(5) = 0
      go to 30
C     --- 19 (digit after '*'): parse numeric prefix PAR and dispatch --
  230 I64 = SCAN1
      I56 = I64 - 1
      call SYTINT(INS, I56, PAR)
      SCAN1 = I56
      call SCAN
      go to 25
C     --- 20 (*MF / unknown after digit): enter verbatim listing mode --
  240 I111 = 1
      REGIM(7) = 0
      I36 = NDAB2
      call ENDSTR
      if (NDAB2 .eq. I36) call BEGSTR
      if (PAR .ne. 1) PAR = 0
      return
C     --- Verbatim listing mode (*MF ... ///): print cards as-is ---
  300 if (NDAB1 - PAGE4 .lt. PAGE5) go to 305
      call ENDPG
      call BEGPG
  305 call GETSTR(I112)
      INS3 = INS3 - 1
  306 I113 = D4
      call RNSYMB(INS, 1, I113, 1, 3)
      if (I113 .eq. D2) go to 380
      I114 = 0
      call RNSYMB(INS, 7, I113, 1, 3)
      if (I113 .eq. D3) I114 = 2
      I115 = 0
      I116 = 1
      I66 = NDAB2 / 2
      if (I66 * 2 .eq. NDAB2) I115 = 1
      if (REGIM(1) .ne. 1) I116 = 0
      I117 = 64 * I115 * I116
      I120 = PAGE1 + 5 + I117
      I121 = -10 * (1 - PAR) + PAGE1 + PAGE2 + I117
      I122 = INS3 - INS2 + 1
      I123 = INS2
      STR2 = I120
      if (INS2 .lt. 7) STR2 = PAGE1 + INS2 + I117 - 2
  310 STR3 = STR2 + I122 - 1
      if (STR3 .gt. I121) STR3 = I121
      I124 = STR3 - STR2 + 1
      I125 = I122 - I124
      if (PAR .eq. 1) go to 320
      if (I125 .ne. 0) go to 320
      call RNSYMB(INS, 73, STR, I121 + 3, 8)
      STR3 = I121 + 10
  320 call RNSYMB(INS, I123, STR, STR2, I124)
      if (I126 .eq. 1) STR2 = STR2 - 1
      I126 = 0
      call TOPAGE
      do 330 I45 = STR2, STR3
      call RSYMB(D4, 6, STR, I45)
  330 continue
      NDAB1 = NDAB1 + I114 + 1
      if (I125 .eq. 0) go to 370
      STR2 = I120 - 1
      I122 = I122 - I124
      call RSYMB(D1, 1, STR, STR2)
      I123 = I123 + I124
      STR2 = I120
      I126 = 1
      go to 310
  370 return
  380 REGIM(7) = 1
      call BEGSTR
      go to 38
  390 call KLAIDA(I61)
      return
      return
      end
