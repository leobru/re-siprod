C=======================================================================
C     READNB - Parse node number string and child count from /INS/.
C
C     Skips leading spaces from SC1 and reads the first non-blank token
C     (up to 11 chars, e.g. '2.1.1') right-aligned into NUM(1..2) with
C     length IN1. If NBR.ne.1 (*HCH mode), also parses the following
C     integer child count into IN2 via SYTINT.
C
C     Parameters: none (reads /INS/, /NBR/; updates /NUM/, /SCANER/).
C     Errors: KLAIDA(102) if no token is present before end of card.
C=======================================================================
      subroutine READNB
      integer INS, I1, I2, I3, NUM, IN1, IN2, SC1, SC2, SC3, NBR, B
      common /INS/ INS(24), I1, I2, I3
      common /NUM/ NUM(2), IN1, IN2
      common /SCANER/ SC1, SC2, SC3
      common /NBR/ NBR
      data B /6H      /
      K = 0
   10 call SCAN
      if (SC2 .eq. 8 .and. SC1 .lt. I3) go to 10
      if (SC1 .lt. I3) go to 20
      if (SC2 .ne. 8) go to 20
      IERR = 102
      go to 50
   20 K = K + 1
      if (K .eq. 2) go to 40
      IN1 = 0
      N1 = SC1 - 1
   30 IN1 = IN1 + 1
      call SCAN
      if (SC2 .ne. 8 .and. SC1 .le. I3) go to 30
      if (IN1 .gt. 11) IN1 = 11
      NUM(1) = B
      NUM(2) = B
      N2 = 12 - IN1 + 1
      call RNSYMB(INS, N1, NUM, N2, IN1)
      SC1 = SC1 - 1
      if (NBR .eq. 1) go to 99
      go to 10
   40 N3 = SC1 - 1
      call SYTINT(INS, N3, IN2)
      go to 99
   50 call KLAIDA(IERR)
   99 return
      end
