C=======================================================================
C     FIRCAR - Pre-parse header commands on the first *RED card.
C
C     Reads the first card via GETSTR and scans leading '*' directives
C     that must take effect before BEGPG initializes the first page:
C       *nST... (Format A / header / footer via STAATP),
C       *nN / *NN (initial page number / suppress numbering),
C       *nMCP w h (custom page size via CHAPAG),
C       *RG (enable page frame), *RU (wide single-page layout).
C     Stops at the first unrecognized command or text and leaves SC1
C     pointing to the unconsumed remainder of the card.
C
C     Parameters: none (updates /INS/, /SCANER/, /NDAB/, /REGIM/).
C=======================================================================
      subroutine FIRCAR
      integer INS, I1, I2, I3, ND1, ND2, ND3, SC1, SC2, SC3
      integer REGIM, ARPI, B, ST, ITAB(3)
      dimension IG(14)
      common /INS/ INS(24), I1, I2, I3
      common /NDAB/ ND1, ND2, ND3(2)
      common /SCANER/ SC1, SC2, SC3
      common /REGIM/ REGIM(16)
      common /ARPI/ ARPI
      data B, ST /6H      , 6HST    /
      data ITAB /6HRG    , 6HRU    , 6HMCP   /
      call GETSTR(IG)
      SC1 = I2
      N2 = I2
   10 call SCAN
      if (SC2 .eq. 8) go to 10
      if (SC2 .ne. 7) go to 90
      N3 = 1
      call SCAN
      SC1 = SC1 - 1
      if (SC2 .eq. 19) call SYTINT(INS, SC1, N3)
      N4 = SC2
      M = B
      call RNSYMB(INS, SC1, M, 1, 2)
      if (M .ne. ST) go to 20
      SC1 = SC1 + 2
      N5 = SC1
      call STAATP(N3)
      if (N5 .eq. SC1) go to 90
      go to 80
   20 N6 = N3
      M = B
      call SCAN
      if (SC2 .ne. 12) go to 30
      call SCAN
      if (SC2 .ne. 12) go to 25
      REGIM(5) = 0
      go to 80
   25 ND2 = N3 - 1
      SC1 = SC1 - 1
      go to 80
   30 SC2 = N4
      if (SC2 .ne. 19) go to 40
      SC1 = SC1 - 1
      call RNSYMB(INS, SC1, M, 1, 3)
      if (M .ne. ITAB(3)) go to 90
      SC1 = SC1 + 3
      call CHAPAG(N6)
      go to 80
   40 call RNSYMB(INS, SC1 - 1, M, 1, 2)
      if (M .ne. ITAB(1)) go to 50
      SC1 = SC1 + 1
      REGIM(8) = 0
      go to 80
   50 if (M .ne. ITAB(2)) go to 90
      SC1 = SC1 + 1
      REGIM(1) = 10
   80 N2 = SC1
      if (SC1 .lt. I3) go to 10
   90 SC1 = N2
      return
      end
