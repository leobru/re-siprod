C=======================================================================
C     KOKSEK - Identify whether active cell is on first row or column
C              (Lithuanian "kokia sekcija" = which cell).
C
C     Clears SEK(1..2), then sets SEK(1)=1 if this is the first row
C     (SL2=1, needs top border) and SEK(2)=1 if this is the first
C     column (T1=1, needs left border).
C
C     Parameters: none (reads /SLY/, /TAB/; updates /SEK/).
C=======================================================================
      subroutine KOKSEK
      integer SEK, SL1, SL2, L1, L2, L3, T1, T2, T3, T4, NUST, ND1, ND2
      integer NL1, NL2, I
      common /SEK/ SEK(4)
      common /SLY/ SL1, SL2
      common /LYG/ L1, L2, L3(4)
      common /TAB/ T1, T2(2), T3, T4
      common /NUST/ NUST(10)
      common /NDAB/ ND1, ND2(3)
      common /NDABL/ NL1, NL2
      do 10 I = 1, 2
      SEK(I) = 0
   10 continue
      if (SL2 .eq. 1) SEK(1) = 1
      if (T1 .eq. 1) SEK(2) = 1
      return
      end
