C=======================================================================
C     WRREM - Draw one border line segment into sheet image E1/E2/E3
C             (Lithuanian "rasyti rema" = write frame).
C
C     Selects sheet buffer E1, E2, or E3 from L3(1)+1 (or SEK(4)+1 for
C     bottom side S1=2) and calls PILDYK(Ek(S5), S2, S3, S4, S6).
C
C     Parameters: none (reads /SEK/, /LYG/, /SEP/; updates /EGO/).
C=======================================================================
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
