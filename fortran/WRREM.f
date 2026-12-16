      subroutine WRREM
      integer SEK, L1, L2, L3, S1, S2, S3, S4, S5, S6, E1, E2, E3, E4
      common /SEK/ SEK(4)
      common /LYG/ L1, L2, L3(4)
      common /SEP/ S1, S2, S3, S4, S5, S6
      common /EGO/ E1(2400), E2(2400), E3(2400), E4(6201)
      K = L3(1) + 1
      if (S1 .eq. 2) K = SEK(4) + 1
      go to (10, 20, 30), K
   10 call PILDYK(E1(S5), S2, S3, S4, S6)
      go to 99
   20 call PILDYK(E2(S5), S2, S3, S4, S6)
      go to 99
   30 call PILDYK(E3(S5), S2, S3, S4, S6)
   99 return
      end
