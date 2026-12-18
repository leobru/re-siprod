C=======================================================================
C     LYGPAR - Update row maximum page/half position and rewind /SEK/
C              (Lithuanian "lygio parametrai" = row parameters).
C
C     If the active cell ended at a deeper sheet/half (SEK(4), SEK(3))
C     than the row maximum (L3(2), L3(4)), updates L3(2) and L3(4).
C     Then rewinds SEK(3), SEK(4) back to the row start (L3(3), L3(1))
C     for the next column in the row.
C
C     Parameters: none (reads /REGIM/; updates /LYG/, /SEK/).
C=======================================================================
      subroutine LYGPAR
      integer L1, L2, L3, ND1, ND2, ND3, SEK, REGIM
      common /LYG/ L1, L2, L3(4)
      common /NDAB/ ND1, ND2, ND3(2)
      common /SEK/ SEK(4)
      common /REGIM/ REGIM(16)
      if (SEK(4) .lt. L3(2)) go to 20
      if (SEK(4) .ne. L3(2)) go to 10
      if (REGIM(1) .ne. 1) go to 20
      if (SEK(3) .le. L3(4)) go to 20
   10 L3(2) = SEK(4)
      L3(4) = SEK(3)
   20 SEK(3) = L3(3)
      SEK(4) = L3(1)
      return
      end
