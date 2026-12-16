      subroutine FILLS(A)
      common /STR/ STR(24), ISTR1, ISTR2, ISTR3
      integer A, STR, N
      N = ISTR3 - ISTR1 + 1
      call FILL(N, A)
      return
      end
