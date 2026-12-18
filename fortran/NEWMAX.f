C=======================================================================
C     NEWMAX - Track deepest sheet line L2 reached in a table row.
C
C     Compares current sheet/half (SEK(4), SEK(3)) against the row
C     maximum (L3(2), L3(4)):
C       N=1: updates L2 = ND1 if current position is at or beyond the
C            deepest sheet/half and ND1 > L2.
C       N=2: called from ENDPG on a page advance; resets L2 = 1 when
C            moving onto a strictly new sheet/half.
C
C     Parameters:
C       N (in) - mode (1=end of cell, 2=page break in ENDPG).
C     Side effects: updates /LYG/ (L2).
C=======================================================================
      subroutine NEWMAX(N)
      integer L1, L2, L3, ND1, ND2, ND3, SEK, REGIM
      common /LYG/ L1, L2, L3(4)
      common /NDAB/ ND1, ND2, ND3(2)
      common /SEK/ SEK(4)
      common /REGIM/ REGIM(16)
      if (N .eq. 2) go to 10
      if (ND1 .le. L2) go to 99
   10 if (SEK(4) .lt. L3(2)) go to 99
      if (SEK(4) .ne. L3(2)) go to 20
      if (REGIM(1) .ne. 1 .and. N .eq. 2) go to 99
      if (REGIM(1) .ne. 1) go to 20
      if (SEK(3) .lt. L3(4)) go to 99
      if (SEK(3) .eq. L3(4) .and. N .eq. 2) go to 99
   20 L2 = ND1
      if (N .eq. 2) L2 = 1
   99 return
      end
