C=======================================================================
C     HOWSMB - Determine 1- or 2-digit slice of a RASPS-formatted word.
C
C     Inspects byte 5 of right-justified 2-digit ASCII word A: sets
C     W2=1, W1=6 if byte 5 is blank (single digit), else W2=2, W1=5
C     (two digits), for subsequent WRIKOR(A, W1, W2).
C
C     Parameters:
C       A (in) - word containing 1- or 2-digit integer in bytes 5..6.
C     Side effects: updates /WHO/ (W1, W2).
C=======================================================================
      subroutine HOWSMB(A)
      integer A, W1, W2, T, B
      common /WHO/ W1, W2
      data B /6H      /
      T = B
      call RSYMB(A, 5, T, 6)
      W2 = 2
      if (T .eq. B) W2 = 1
      W1 = 7 - W2
      return
      end
