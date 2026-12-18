C=======================================================================
C     SYTINT - Parse an unsigned decimal integer from a character array.
C
C     Skips non-digit characters starting at byte position N in A,
C     finds the contiguous run of digits ('0'..'9', octal 60B..71B),
C     converts it via assembly routine RINT, and advances N past the
C     last digit.
C
C     Parameters:
C       A (in)     - packed 6-char word array containing text.
C       N (in/out) - 1-based start byte; updated to byte after digits.
C       K (out)    - parsed integer value.
C=======================================================================
      subroutine SYTINT(A, N, K)
      integer A
      data N0, N9, NZ /60B, 71B, 0B/
      M = NZ
      I = N
   10 call RSYMB(A, I, M, 6)
      if (M .gt. N9) go to 20
      if (M .lt. N0) go to 20
      go to 30
   20 I = I + 1
      go to 10
   30 J = I
   40 J = J + 1
      call RSYMB(A, J, M, 6)
      if (M .gt. N9) go to 50
      if (M .lt. N0) go to 50
      go to 40
   50 L = J - I
      call RINT(A, I, L, K, IERR)
      N = J
      return
  100 format(I7,'SKAICIUS')
      end
