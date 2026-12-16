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
