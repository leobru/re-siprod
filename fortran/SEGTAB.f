C=======================================================================
C     SEGTAB - Main driver for *ST (unruled) and *SL (ruled) tables.
C
C     Validates column count (<= 24 bounds) and rightmost column bound
C     against IS3, clears overflow sheets E2/E3 and border flags /LRE/,
C     flushes any pending line, and reads table cards until '$'
C     (T4=10). On each card, parses leading 'k)' cell headers, updates
C     column-seen bitmask /ATV/, invokes ANATXT to slice cell text,
C     RASTXT to format each cell via SPAUD, and SEKGIR/SEKLYG to draw
C     *SL grid borders and advance rows.
C
C     Parameters: none (updates /STR/, /INS/, /TXT/, /TAB/, /LYG/,
C                 /LRE/, /ATV/, /SLY/, /EGO/, /DYD/, /SEK/, /INF/,
C                 /SCANER/, /NUST/, /NDAB/).
C     Errors: KLAIDA(63, 64, 66, 67, 68, 69).
C=======================================================================
      subroutine SEGTAB
      integer STR, IS1, IS2, IS3, INS, I1, I2, I3
      integer T1, T2, T3, T4, TB1, TB2, TB3, TB4, TB5
      integer L1, L2, L3, LRE, ATV1, ATV2, SL1, SL2
      integer E1, E2, E3, E4, D1, D2, D3, LNT, SEK
      integer INF1, INF2, INF3, NRD1, NRD2, SC1, SC2, SC3
      integer NUST, RUSIS, ND1, ND2, ND3, ND4, P1, P2, P3, P4
      integer REGIM, B, M
      common /STR/ STR(24), IS1, IS2, IS3
      common /INS/ INS(24), I1, I2, I3
      common /TXT/ T1, T2, T3, T4
      common /TAB/ TB1, TB2, TB3, TB4, TB5
      common /LYG/ L1, L2, L3(4)
      common /LRE/ LRE(20)
      common /ATV/ ATV1, ATV2
      common /SLY/ SL1, SL2
      common /EGO/ E1(2400), E2(2400), E3(2400), E4(6201)
      common /DYD/ D1, D2, D3
      common /LNT/ LNT
      common /SEK/ SEK(4)
      common /INF/ INF1, INF2, INF3
      common /NRD/ NRD1(24), NRD2
      common /SCANER/ SC1, SC2, SC3
      common /NUST/ NUST(10)
      common /RUSIS/ RUSIS
      common /NDAB/ ND1, ND2, ND3, ND4
      common /PAGE/ P1(3), P2, P3, P4
      common /REGIM/ REGIM(16)
      data B, M /6H      , 6H      /
      N2 = NRD2 * (2 - LNT)
      N3 = IS3 - IS2 + 1
      if (N2 .le. 24) go to 10
      IERR = 63
      go to 90
   10 N4 = 0
      call RSYMB(NRD1, N2, N4, 6)
      if (N4 + IS2 - 1 .le. IS3) go to 15
      IERR = 64
      go to 90
   15 NUST(9) = 0
      do 18 I = 1, 2400
      E2(I) = B
      E3(I) = B
   18 continue
      do 20 J = 1, 20
      LRE(J) = 0
   20 continue
      SL2 = 0
      TB1 = 0
      if (IS1 .eq. IS2) go to 22
      call ENDSTR
      call BEGSTR
   22 if (2 * LNT + ND1 .le. P2 + P3 - 3) go to 24
      call ENDPG
      call BEGPG
   24 L2 = ND1
      TB4 = 0
      K = 0
      SC1 = I3 + 1
      ATV1 = 0B
      L3(1) = 0
      L3(2) = 0
      if (REGIM(1) .ne. 1) go to 28
      M1 = ND2 / 2
      if (M1 * 2 .ne. ND2) go to 26
      L3(3) = 1
      L3(4) = 1
      go to 28
   26 L3(3) = 0
      L3(4) = 0
      SEK(4) = 0
   28 SEK(1) = 10
      SEK(3) = L3(4)
      call SEKLYG
   30 if (SC1 .lt. I3) go to 65
      call GETSTR(IG)
      SC1 = I2
      K = K + 1
      N5 = SC1
      call SCAN
      if (SC2 .eq. 19) go to 35
      if (K .ne. 1) go to 62
      IERR = 66
      go to 90
   35 N6 = SC1 - 1
      call SYTINT(INS, N6, N7)
      SC1 = N6
      call SCAN
      if (SC2 .ne. 25) go to 38
      T1 = N7
      go to 40
   38 if (K .ne. 1) go to 62
      IERR = 67
      go to 90
   40 INF1 = ATV1
      INF2 = T1
      call RWINF
      ATV1 = INF1
      ATV2 = INF3
      if (K .eq. 1) go to 55
      if (IS1 .eq. IS2) go to 52
      do 45 L = IS2, IS1
      call RSYMB(STR, L, M, 6)
      if (M .ne. 6H      ) go to 48
   45 continue
      go to 52
   48 M2 = ND2
      call ENDSTR
      if (M2 .eq. ND2) call BEGSTR
   52 if (LNT .eq. 1) call SEKGIR
      call SEKDYD
      call NEWMAX(1)
      call LYGPAR
   55 TB4 = 0
      TB5 = 0
      if (ATV2 .ne. 1 .and. T1 .gt. TB1) go to 58
      if (LNT .eq. 1) call SEKGIR
      call SEKLYG
      ND2 = D2
      NUST(9) = D3
      go to 65
   58 if (K .eq. 1) go to 65
      ND1 = L1 + LNT
      ND2 = ND2 - D1 + 1
      NUST(9) = NUST(9) - D1 + 1
      go to 65
   62 SC1 = N5
   65 if (TB4 .eq. 1) go to 75
      TB1 = T1
      if (TB1 .gt. 0 .and. TB1 .le. NRD2 - LNT) go to 70
      IERR = 69
      go to 90
   70 TB3 = TB1 * (2 - LNT) + LNT
      TB2 = TB3 - 1
      do 72 J = 1, 20
      LRE(J) = 0
   72 continue
   75 TB4 = 0
      call ANATXT
      if (T1 .ne. 0) go to 80
      if (T4 .ne. 1) TB4 = 1
   80 if (TB1 .le. NRD2) go to 85
      IERR = 68
      go to 90
   85 call RASTXT
      if (T4 .ne. 10) go to 30
      go to 95
   90 call KLAIDA(IERR)
   95 do 98 II = 1, 24
      STR(II) = B
   98 continue
      T4 = 0
      return
      end
