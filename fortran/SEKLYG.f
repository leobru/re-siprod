C=======================================================================
C     SEKLYG - Advance to the next table row and draw row borders
C              (Lithuanian "sekantis lygis" = next level/row).
C
C     In ruled *SL tables (LNT=1), invokes SEKGIR with SL1=10 to draw
C     all remaining row borders down to the deepest line L2. Resets
C     per-row bitmask ATV1 and overflow counter PLN, advances row top
C     L1=L2, and handles page/half-sheet wrap when L2 reaches the page
C     bottom P2+P3 (calling BEGPG with APJ=10 when opening a right
C     2-up half on sheet 0). Increments row counter SL2 and sets
C     ND1 = L1 + LNT.
C
C     Parameters: none (updates /LYG/, /SEK/, /ATV/, /INF/, /PLN/,
C                 /NUST/, /DYD/, /SLY/, /NDAB/, /APJ/).
C     Errors: KLAIDA(65) if overflow sheet count exceeds 2.
C=======================================================================
      subroutine SEKLYG
      integer TAB1, TAB2, AINF1, INF2, INF3, ATV1, ATV2, D1, D2, D3, APJ
      integer L1, L2, L3, SEK, LNT, ST1, ST2, SL1, SL2
      integer NUST, PLN, P1, P2, P3, P4, REGIM, T1, T2, ND1, ND2
      common /TAB/ TAB1, TAB2(4)
      common /INF/ AINF1, INF2, INF3
      common /ATV/ ATV1, ATV2
      common /DYD/ D1, D2, D3
      common /APJ/ APJ
      common /LYG/ L1, L2, L3(4)
      common /SEK/ SEK(4)
      common /LNT/ LNT
      common /STL/ ST1, ST2
      common /SLY/ SL1, SL2
      common /NUST/ NUST(10)
      common /PLN/ PLN
      common /PAGE/ P1(3), P2, P3, P4
      common /REGIM/ REGIM(16)
      common /TXT/ T1, T2(3)
      common /NDAB/ ND1, ND2(3)
      SEK(4) = L3(2)
      SEK(3) = L3(4)
      if (LNT .ne. 1 .or. SEK(1) .eq. 10) go to 10
      SL1 = 10
      call SEKGIR
      SL1 = 0
   10 PLN = 0
      L1 = L2
      ATV1 = 0B
      AINF1 = 0B
      INF2 = T1
      call RWINF
      ATV1 = AINF1
      L3(1) = L3(2)
      L3(3) = L3(4)
      if (L2 - P2 .lt. P3) go to 50
      NUST(9) = NUST(9) + 1
      if (NUST(9) .gt. D3) D3 = NUST(9)
      if (REGIM(1) .ne. 1) go to 30
      L3(3) = L3(3) + 1
      if (L3(3) .eq. 2) L3(3) = 0
      L3(4) = L3(3)
      SEK(3) = L3(3)
      M = 64
      if (L3(3) .eq. 0) M = -64
      if (L3(3) .ne. 0) go to 40
   30 L3(1) = L3(1) + 1
      L3(2) = L3(1)
      SEK(4) = L3(1)
      if (L3(1) .gt. 2) call KLAIDA(65)
   40 if (SEK(4) .ne. 0) go to 45
      if (L3(3) .eq. 0) go to 45
      APJ = 10
      call BEGPG
      APJ = 0
   45 L1 = P2 + 1
      L2 = L1
   50 ND1 = L1 + LNT
      SL2 = SL2 + 1
      return
      end
