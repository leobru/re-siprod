C=======================================================================
C     TOKREZ - Parse column-boundary integer list after *ST or *SL.
C
C     Clears M(1..10) to blanks, then scans space-separated decimal
C     integers from SC1 to I3 in /INS/, packing each integer as a
C     single low byte into byte N of array M via RSYMB.
C
C     Parameters:
C       M (out) - array receiving packed 1-byte column positions.
C       N (out) - number of integer positions parsed.
C     Side effects: updates /SCANER/.
C     Errors: KLAIDA(61) if a non-digit token is encountered.
C=======================================================================
      subroutine TOKREZ(M, N)
      integer SC1, SC2, SC3, INS, I1, I2, I3, M(10), B
      common /SCANER/ SC1, SC2, SC3
      common /INS/ INS(24), I1, I2, I3
      data B /6H      /
      do 10 I = 1, 10
      M(I) = B
   10 continue
      N = 0
   20 call SCAN
      K1 = SC1 - 1
      if (SC2 .eq. 8 .and. SC1 .lt. I3) go to 20
      if (SC2 .ne. 19) go to 30
      K2 = SC1 - 1
      call SYTINT(INS, K2, K3)
      SC1 = K2
      N = N + 1
      call RSYMB(K3, 6, M, N)
      if (SC1 .lt. I3) go to 20
      go to 99
   30 K4 = 61
      call KLAIDA(K4)
   99 return
      end
