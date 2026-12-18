C=======================================================================
C     KOKSON - Prepare WRREM line-drawing parameters for one cell side
C              (Lithuanian "koks sonas" = which side).
C
C     Dispatches on side S1 in /SEP/:
C       1 (top) / 2 (bottom): horizontal '-' (stride S4=1) across
C         columns A3+1..A4-1 at row A1 or A2.
C       3 (left) / 4 (right): vertical 'I' (stride S4=132, one sheet
C         line) at column A3 or A4 from row A1 down to A2 (or page
C         bottom if cell crosses a page boundary).
C     Stores start/end/stride/row-offset/glyph in S2..S6 of /SEP/.
C
C     Parameters: none (reads /ADR/, /SEK/, /LYG/, /REGIM/, /LRE/,
C                 /PAGE/; updates /SEP/).
C=======================================================================
      subroutine KOKSON
      integer S1, S2, S3, S4, S5, S6, A1, A2, A3, A4
      integer SEK, L1, L2, L3, REGIM, LRE, P1, P2, P3, P4, B
      common /SEP/ S1, S2, S3, S4, S5, S6
      common /ADR/ A1, A2, A3, A4
      common /SEK/ SEK(4)
      common /LYG/ L1, L2, L3(4)
      common /REGIM/ REGIM(16)
      common /LRE/ LRE(20)
      common /PAGE/ P1(3), P2, P3, P4
      data B /6HI.-   /
      S6 = 0
      go to (10, 10, 20, 20, 99), S1
   10 S2 = A3 + 1
      S3 = A4 - 1
      S4 = 1
      call RSYMB(B, 3, S6, 6)
      S5 = A1
      if (S1 .ne. 2) go to 15
      S5 = A2
      if (LRE(1) .ne. 0) S5 = A2 + LRE(1) - 2
   15 go to 99
   20 S4 = 132
      S2 = A3
      if (S1 .eq. 4) S2 = A4
      N = A2
      if (L3(1) .eq. SEK(4)) go to 30
   25 N = (P2 + P3) * 22 - 21
      go to 40
   30 if (REGIM(1) .ne. 1) go to 40
      if (L3(3) .eq. SEK(3)) go to 40
      go to 25
   40 S3 = (N - A1) * 6 + S2
      call RSYMB(B, 1, S6, 6)
      S5 = A1
   99 return
      end
