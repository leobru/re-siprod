C=======================================================================
C     CHAPAG - Parse *nMCP w h custom page-size parameters on card 1.
C
C     Called from FIRCAR after '*[n]MCP'. Enables custom page sizing
C     (REGIM(10)=10), sets duration counter NUST(8), parses two decimal
C     integers w (NUST(6)) and h (NUST(7)) from /INS/, and validates
C     them against sheet bounds (64 or 128 cols x 66 lines).
C
C     Parameters:
C       N (in) - number of pages for *nMCP (0 = until cancelled).
C     Side effects: updates /REGIM/, /NUST/, /SCANER/.
C     Errors: KLAIDA(20) if integer missing; KLAIDA(40) if out of range.
C=======================================================================
      subroutine CHAPAG(N)
      integer NUST, REGIM, SC1, SC2, SC3, INS, I1, I2, I3, PAGE
      common /NUST/ NUST(10)
      common /REGIM/ REGIM(16)
      common /SCANER/ SC1, SC2, SC3
      common /INS/ INS(24), I1, I2, I3
      common /PAGE/ PAGE(6)
      REGIM(10) = 10
      NUST(8) = N
      if (NUST(8) .ne. 0) NUST(8) = NUST(8) + 1
      K1 = 0
   10 call SCAN
      if (SC2 .ne. 19) call KLAIDA(20)
      K2 = SC1 - 1
      call SYTINT(INS, K2, K3)
      SC1 = K2 + 1
      K1 = K1 + 1
      if (K1 .ne. 1) go to 20
      NUST(6) = K3
      go to 10
   20 NUST(7) = K3
      K4 = 64
      if (REGIM(1) .ne. 1) K4 = 128
      K5 = 66
      if (NUST(6) .gt. K4 .or. NUST(7) .gt. K5) call KLAIDA(40)
      SC1 = K2
      if (SC1 .eq. I3) SC1 = SC1 + 1
      return
      end
