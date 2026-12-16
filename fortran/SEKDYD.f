      subroutine SEKDYD
      integer SEK, L1, L2, L3, D1, D2, D3, REGIM
      common /SEK/ SEK(4)
      common /LYG/ L1, L2, L3(4)
      common /DYD/ D1, D2, D3
      common /REGIM/ REGIM(16)
      K = 0
      if (L3(1) .eq. SEK(4)) go to 10
      K = 1
      if (L3(1) + 1 .ne. SEK(4)) K = 2
   10 if (REGIM(1) .ne. 1) go to 30
      if (L3(3) .eq. SEK(3)) go to 20
      D1 = 2 * K + 2
      if (L3(3) .eq. 1) D1 = 2 * K
      go to 99
   20 D1 = 2 * K + 1
      go to 99
   30 D1 = K + 1
   99 return
      end
