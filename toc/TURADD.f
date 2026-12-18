C=======================================================================
C     TURADD - Enter one *T heading in the table of contents.
C
C     Called by TITLE (TOC variant) with the heading text INS(NA..NB).
C     Does nothing unless *TUR was given (TURON=10).  Strips leading
C     blanks, truncates the text so that at least two leader dots and
C     the page number fit, places it left-aligned in /STR/ at IS2,
C     calls WRITUR (which takes STR(IS2..), page ND2), then restores
C     /STR/ for TITLE.
C
C     Parameters:
C       NA, NB (in) - first and last column of the heading in INS.
C=======================================================================
      subroutine TURADD(NA, NB)
      integer TURON, J1, J2, F1, F2, F3, F4, F5, F6, F7, F8
      integer STR, IS1, IS2, IS3, INS, I1, I2, I3, SAV(24), B
      integer TURN, TURT
      common /TUR/ TURON, TURN, TURT(4)
      common /JAU/ J1, J2
      common /FOR/ F1, F2, F3, F4, F5, F6, F7, F8
      common /STR/ STR(24), IS1, IS2, IS3
      common /INS/ INS(24), I1, I2, I3
C     Decimal 32, not 40B: dispak's *fortran gives octal DATA constants
C     extra high bits, so 40B would not equal a byte fetched into M = 0.
      data B, KB /6H      , 32/
      if (TURON .ne. 10) return
      N1 = NA
   10 if (N1 .gt. NB) return
      M = 0
      call RSYMB(INS, N1, M, 6)
      if (M .ne. KB) go to 20
      N1 = N1 + 1
      go to 10
   20 N2 = NB - N1 + 1
      N3 = IS3 - IS2 + 1
      if (J1 .eq. 10) N3 = F6
      N3 = N3 - 6
      if (N2 .gt. N3) N2 = N3
      if (N2 .le. 0) return
      do 30 I = 1, 24
      SAV(I) = STR(I)
      STR(I) = B
   30 continue
      call RNSYMB(INS, N1, STR, IS2, N2)
      call WRITUR
      do 40 I = 1, 24
      STR(I) = SAV(I)
   40 continue
      return
      end
