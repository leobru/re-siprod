C=======================================================================
C     ENDPG - Finish the current page and print the sheet when complete.
C
C     Flushes any pending line in /STR/ via TOPAGE, renders running
C     headers/footers via VIAPUZ, and decides whether the physical
C     sheet is ready to print (always in wide/Format A or forced T2=10;
C     on even pages or odd-page *nN transitions in 2-up mode).
C     During tables (NUST(2)=1), tracks overflow sheets E2/E3 in SEK(4)
C     (KLAIDA(65) if >= 3). Prints E1 to line printer RPT times (128
C     chars/line), decrements Format A / *MCP page counters (reverting
C     geometry via NUSTA when expired), and applies deferred *nN page
C     numbers from NUST(10).
C
C     Parameters: none (updates /EGO/, /NDAB/, /PAGE/, /STAND/, /SEK/,
C                 /DYD/, /PLN/, /NUST/, /REGIM/).
C     Errors: KLAIDA(65) on excessive table row page overflow.
C=======================================================================
      subroutine ENDPG
      integer E1, E2, E3, E4, P1, P2, P3, P4, REGIM
      integer ND1, ND2, ND3, ND4, L1, L2, L3, D1, D2, D3
      integer T1, T2, ST1, ST2, ST3, ST4, PLN, RPT, SEK, NUST, B
      common /EGO/ E1(2400), E2(2400), E3(2400), E4(6201)
      common /PAGE/ P1, P2, P3, P4(3)
      common /REGIM/ REGIM(16)
      common /NDAB/ ND1, ND2, ND3, ND4
      common /LYG/ L1, L2, L3(4)
      common /DYD/ D1, D2, D3
      common /TXT/ T1(3), T2
      common /STAND/ ST1, ST2, ST3(2), ST4(2)
      common /PLN/ PLN
      common /RPT/ RPT
      common /SEK/ SEK(4)
      common /NUST/ NUST(10)
      data B /6H      /
  100 format(1H1)
  200 format(10(21A6,A2))
      N1 = P4(1) + P4(2)
      if (T2 .ne. 10) go to 10
      if (ST3(1) .ne. 0 .or. ST3(2) .ne. 0) call VIAPUZ
      go to 30
   10 if (ND1 .le. N1) call TOPAGE
      if (ST3(1) .ne. 0 .or. ST3(2) .ne. 0) call VIAPUZ
      if (NUST(2) .eq. 1) NUST(9) = NUST(9) + 1
      if (NUST(9) .gt. D3) D3 = NUST(9)
      if (REGIM(1) .ne. 1) go to 30
      M1 = ND2 / 2
      if (NUST(2) .eq. 1) SEK(3) = 1
      if (M1 * 2 .ne. ND2) go to 20
      if (NUST(2) .eq. 1) SEK(3) = 0
      go to 25
   20 if (REGIM(11) .ne. 0) go to 60
      M2 = NUST(10) / 2
      if (M2 * 2 .ne. NUST(10)) go to 60
      N2 = 65 + P1
   25 N2 = P1 + 1
      P3 = 1
   30 N3 = P4(1) + P4(2) + P4(3)
      if (NUST(2) .ne. 1 .or. T2 .eq. 10) go to 35
      SEK(4) = SEK(4) + 1
      if (SEK(4) .ge. 3) call KLAIDA(65)
      if (SEK(4) .ge. 1) go to 60
   35 K1 = 1
      if (K1 .lt. RPT) K1 = RPT
   40 print 100
      do 50 I = 1, N3
      J1 = (I - 1) * 22 + 1
      J2 = J1 + 21
      print 200, (E1(K), K = J1, J2)
   50 continue
      K1 = K1 - 1
      if (K1 .ge. 1) go to 40
      if (T2 .eq. 10) go to 90
      go to 65
   60 PLN = PLN + 1
      call NEWMAX(2)
   65 ST2 = ST2 - 1
      if (ST2 .eq. 0) go to 70
      if (REGIM(10) .eq. 1) go to 90
      NUST(8) = NUST(8) - 1
      call NUSTA
      if (NUST(8) .ne. 0) go to 90
   70 if (ST1 .ne. 0) REGIM(1) = 1
      ST1 = 1
      REGIM(10) = 10
      NUST(6) = 63
      if (REGIM(1) .eq. 10) NUST(6) = 127
      NUST(7) = 66
      call NUSTA
      REGIM(10) = 1
   90 if (REGIM(11) .eq. 0) ND2 = NUST(10)
      REGIM(11) = 1
      return
      end
