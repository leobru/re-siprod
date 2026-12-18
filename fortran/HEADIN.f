C=======================================================================
C     HEADIN - Format a chapter or section heading (auxiliary routine).
C
C     When H2.ne.2, starts a new page and centers the heading via
C     TITLE. When H2=2, skips 2 lines (forcing a page break if <= 10
C     lines remain), indents /FORMA/ temporarily, formats INS(SC1..I3-1)
C     via DOUBLE, and skips 2 more lines. Sets H1=10 while active and
C     advances SC1 past I3.
C
C     Parameters: none (updates /HED/, /FORMA/, /REGIM/, /NUST/,
C                 /SCANER/, /NDAB/).
C     Errors: KLAIDA(110) if narrowed text width <= 5.
C=======================================================================
      subroutine HEADIN
      integer INS, I1, I2, I3, STR, IS1, IS2, IS3, H1, H2
      integer SC1, SC2, SC3, ND1, ND2, ND3, FORMA, REGIM, NUST, PAGE
      common /INS/ INS(24), I1, I2, I3
      common /STR/ STR(24), IS1, IS2, IS3
      common /HED/ H1, H2
      common /SCANER/ SC1, SC2, SC3
      common /NDAB/ ND1, ND2, ND3(2)
      common /FORMA/ FORMA(16)
      common /REGIM/ REGIM(16)
      common /NUST/ NUST(10)
      common /PAGE/ PAGE(6)
      H1 = 10
      if (H2 .eq. 2) go to 10
      I1 = SC1
      call ENDPG
      call BEGPG
      call TITLE
      go to 30
   10 call ENDSTR
      call BEGSTR
      ND1 = ND1 + 2
      if (ND1 .le. PAGE(4) + PAGE(5) - 10) go to 15
      call ENDPG
      call BEGPG
   15 REGIM(9) = 0
      NUST(4) = 0
      FORMA(11) = IS2 + 2
      FORMA(12) = FORMA(12) - 7
      if (FORMA(12) .gt. 5) go to 20
      IERR = 110
      go to 25
   20 N = I3 - 1
      call DOUBLE(SC1, N)
      REGIM(9) = 1
      call ENDSTR
      call BEGSTR
      ND1 = ND1 + 2
      if (ND1 .le. PAGE(4) + PAGE(5)) go to 22
      call ENDPG
      call BEGPG
   22 go to 30
   25 call KLAIDA(IERR)
   30 H1 = 0
      SC1 = I3 + 1
      return
      end
