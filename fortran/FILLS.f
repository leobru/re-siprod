C=======================================================================
C     FILLS - Fill the remainder of the current line with char A (*nFc).
C
C     Computes the remaining columns N = ISTR3 - ISTR1 + 1 on the
C     active line in /STR/ and delegates to FILL(N, A).
C
C     Parameters:
C       A (in) - word holding the fill character in byte 6.
C=======================================================================
      subroutine FILLS(A)
      common /STR/ STR(24), ISTR1, ISTR2, ISTR3
      integer A, STR, N
      N = ISTR3 - ISTR1 + 1
      call FILL(N, A)
      return
      end
