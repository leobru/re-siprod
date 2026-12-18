C=======================================================================
C     TITLE - Output centered heading text (*T or *MD).
C
C     Reads text from INS(I1..I3-1), strips leading spaces, and splits
C     it across one or more lines wrapped at word boundaries (width
C     N1-6 for *T, full width N1 for *MD when MEDIUM=10). Centers each
C     segment in /STR/ and flushes it via ENDSTR+BEGSTR. For *T
C     (MEDIUM.ne.10), forces a new page if fewer than 6 lines remain
C     and appends 2 blank lines after the heading.
C
C     TOC variant: a *T heading is also passed to TURADD (table of
C     contents), after any page break, so ND2 is the heading's page.
C
C     Parameters: none (reads /INS/, /MEDIUM/, /PAGE/; updates /STR/,
C                 /NDAB/).
C=======================================================================
      subroutine TITLE
      integer P1, P2, P3, P4, ND1, ND2, STR, IS1, IS2, IS3
      integer INS, I1, I2, I3, MEDIUM
      common /PAGE/ P1(3), P2, P3, P4
      common /NDAB/ ND1, ND2(3)
      common /STR/ STR(24), IS1, IS2, IS3
      common /INS/ INS(24), I1, I2, I3
      common /MEDIUM/ MEDIUM
      data K0, KB /0B, 40B/
      if (MEDIUM .ne. 10) go to 10
      if (IS1 .eq. IS2) go to 15
      go to 12
   10 if (ND1 - P3 - P2 .lt. -5) go to 12
      call ENDPG
      call BEGPG
   12 call ENDSTR
      call BEGSTR
   15 if (MEDIUM .ne. 10) call TURADD(I1, I3 - 1)
      N1 = IS3 - IS2 + 1
      N2 = I1
      N3 = I3 - 1
   20 M = K0
   22 call RSYMB(INS, N2, M, 6)
      if (M .ne. KB) go to 25
      N2 = N2 + 1
      if (N2 .gt. N3) go to 99
      go to 22
   25 N4 = N3 - N2 + 1
      N5 = N4
      N6 = N1 - 6
      if (MEDIUM .eq. 10) N6 = N1
      if (N4 .le. N6) go to 45
      N7 = N6
      N8 = N2 + N6 + 1
      M = K0
      do 30 K = 1, N7
      N8 = N8 - 1
      call RSYMB(INS, N8, M, 6)
      if (M .eq. KB) go to 35
   30 continue
      N8 = N2 + N6
   35 N8 = N8 - 1
      if (N8 .lt. N2) go to 99
      call RSYMB(INS, N8, M, 6)
      if (M .eq. KB) go to 35
      N6 = N8 - N2 + 1
      go to 50
   45 if (N6 .gt. N4) N6 = N4
   50 N9 = (N1 - N6) / 2
      N10 = N9 + IS2
      call RNSYMB(INS, N2, STR, N10, N6)
      call ENDSTR
      call BEGSTR
      N2 = N2 + N6
      if (N2 .le. N3) go to 20
      if (MEDIUM .eq. 10) go to 99
      do 60 K = 1, 2
      call ENDSTR
      call BEGSTR
   60 continue
   99 return
      end
