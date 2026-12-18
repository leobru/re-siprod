C=======================================================================
C     RASTXT - Format one table-cell text slice via SPAUD and finalize
C              multi-sheet tables on '$' (Lithuanian "rasyti teksta").
C
C     Computes cell column margins IS2..IS3 from /NRD/ (narrowed by 2
C     on each side for ruled *SL tables), saves pre-table state on the
C     first cell (PAP=10), and calls SPAUD on INS(T2..T3+1) with
C     NUST(2)=1. Flushes any trailing line in the cell, updates row
C     height/span via SEKGIR, SEKDYD, NEWMAX, LYGPAR, and either
C     starts a new row (SEKLYG) or rewinds ND1/ND2 for the next column
C     in the same row. When T4=1 ('$'), flushes overflow sheets E2/E3
C     through E1/BEGPG/ENDPG, restores document state, and sets T4=10.
C
C     Parameters: none (updates /STR/, /NDAB/, /NDABL/, /NUST/, /TAB/,
C                 /TXT/, /LYG/, /DYD/, /SEK/, /SUT/, /PAP/, /PLN/,
C                 /EGO/, /PUFOR/).
C     Errors: KLAIDA(68) if ruled cell width < 1.
C=======================================================================
      subroutine RASTXT
      integer NRD1, NRD2, PUFOR, R1, R2, SEK, PUS, PAP
      integer SUT1, SUT2, SL1, SL2, SC1, SC2, SC3, D1, D2, D3
      integer PLN, LNT, ST1, ST2, APJ, REGIM, L1, L2, L3
      integer ATV1, ATV2, T1, T2, T3, T4, TB1, TB2, TB3, TB4, TB5
      integer STR, IS1, IS2, IS3, NUST, ND1, ND2, ND3
      integer NDL1, NDL2, E1, E2, E3, E4, P1, P2, INS, I1, I2, I3, M
      dimension IG(14)
      common /NRD/ NRD1(24), NRD2
      common /PUFOR/ PUFOR(7)
      common /RAI/ R1, R2
      common /SEK/ SEK(4)
      common /PUS/ PUS
      common /PAP/ PAP
      common /SUT/ SUT1, SUT2
      common /SLY/ SL1, SL2
      common /SCANER/ SC1, SC2, SC3
      common /DYD/ D1, D2, D3
      common /PLN/ PLN
      common /LNT/ LNT
      common /STL/ ST1, ST2
      common /APJ/ APJ
      common /REGIM/ REGIM(16)
      common /LYG/ L1, L2, L3(4)
      common /ATV/ ATV1, ATV2
      common /TXT/ T1, T2, T3, T4
      common /TAB/ TB1, TB2, TB3, TB4, TB5
      common /STR/ STR(24), IS1, IS2, IS3
      common /NUST/ NUST(10)
      common /NDAB/ ND1, ND2, ND3(2)
      common /NDABL/ NDL1, NDL2
      common /EGO/ E1(2400), E2(2400), E3(2400), E4(6201)
      common /PAGE/ P1, P2(5)
      common /INS/ INS(24), I1, I2, I3
      data M /6H      /
      if (TB5 .eq. 10) go to 15
      NUST(2) = 1
      N1 = 0
      N2 = 0
      call RSYMB(NRD1, TB2, N1, 6)
      call RSYMB(NRD1, TB3, N2, 6)
      if (LNT .ne. 1) go to 10
      N1 = N1 + 2
      N2 = N2 - 2
      if (N1 .gt. N2) call KLAIDA(68)
   10 N3 = T3 - T2 + 1
      N4 = N2 - N1 + 1
      if (PAP .eq. 10) go to 12
      NDL2 = ND2
      NDL1 = ND1
      ST1 = IS2
      ST2 = IS3
      D2 = 0
      D3 = 0
      D1 = 0
      PAP = 10
   12 IS2 = P1 + N1
      IS3 = P1 + N2
      PUS = SEK(3)
      call WTBACK
      IS1 = IS2
      R2 = IS2
   15 if (T3 .eq. 0 .and. T4 .ne. 1) go to 40
      if (T3 .eq. 0) go to 25
      if (TB5 .ne. 10) call KOKSEK
      N5 = I2
      N6 = I3
      N7 = SC1
      I2 = T2
      I3 = T3 + 1
      call SPAUD(IG, K1)
      I2 = N5
      I3 = N6
      SC1 = N7
      if (TB4 .ne. 0) go to 25
   25 if (IS1 .le. IS3 .and. TB4 .ne. 0) go to 35
      if (IS1 .eq. IS2) go to 35
      do 30 I = IS2, IS1
      call RSYMB(STR, I, M, 6)
      if (M .ne. 6H      ) go to 32
   30 continue
      go to 35
   32 M1 = ND2
      call ENDSTR
      if (ND2 .eq. M1) call BEGSTR
   35 if (TB4 .ne. 0) go to 38
      if (LNT .eq. 1) call SEKGIR
      call SEKDYD
      call NEWMAX(1)
      call LYGPAR
   38 if (ND2 .gt. D2) D2 = ND2
      if (NUST(9) .gt. D3) D3 = NUST(9)
   40 if (T4 .eq. 1) go to 45
      if (TB4 .ne. 0) go to 55
      ND1 = L1 + LNT
      if (ATV2 .ne. 1 .and. T1 .gt. TB1) go to 50
   45 call SEKLYG
      NUST(9) = D3
      ND2 = D2
      TB5 = 0
      if (T4 .eq. 1) go to 60
      go to 99
   50 TB5 = 0
      if (D1 .le. 0) D1 = 1
      ND2 = ND2 - D1 + 1
      NUST(9) = NUST(9) - D1 + 1
      go to 99
   55 TB5 = 10
      go to 99
   60 T4 = 10
      NUST(9) = D3
      ND2 = D2
      K2 = 0
      K3 = 0
      if (L3(2) .eq. 0) go to 85
      go to 75
   65 do 68 J = 1, 2400
      E1(J) = E2(J)
   68 continue
      L = 1
      APJ = 10
      ND2 = NDL2
      if (REGIM(1) .ne. 1) go to 70
      M2 = NDL2 / 2
      if (M2 * 2 .eq. NDL2) go to 70
      ND2 = NDL2 + 1
   70 call BEGPG
      if (REGIM(1) .ne. 1) go to 72
      L = L + 1
      if (L .le. 2) go to 70
   72 APJ = 0
      if (L3(2) .eq. 1) go to 85
   75 M3 = L3(2)
      L3(2) = 0
      call ENDPG
      L3(2) = M3
      K3 = K3 + 1
      if (K3 .eq. 1) go to 65
      do 80 II = 1, 2400
      E1(II) = E3(II)
   80 continue
      APJ = 10
      call BEGPG
      if (REGIM(1) .ne. 1) go to 85
      call BEGPG
   85 APJ = 0
      ND1 = L2
      ND2 = NDL2 + NUST(9)
      NUST(2) = 0
      NUST(9) = 0
      do 90 JJ = 1, 4
      L3(JJ) = 0
      SEK(JJ) = 0
   90 continue
      PAP = 0
      SUT1 = 0B
      SUT2 = 0B
      I3 = I3 - 1
      PLN = 0
      call BEGSTR
      PUFOR(7) = IS2
   99 return
      end
