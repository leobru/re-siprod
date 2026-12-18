C=======================================================================
C     READMK - Define a macro (*nM=text$) into /MKR/ and /RMK/.
C
C     On first call (STV.ne.1), resets macro pool counters M1=0, M2=0
C     and sets STV=1. Copies characters starting at SC1 in /INS/ (and
C     subsequent cards via GETSTR) into MKR up to the '$' terminator
C     (SC2=22). Requires macro numbers to be sequential (NRM = M2+1)
C     and records the 2-byte end offset in RMK.
C
C     Parameters: none (reads /NRM/, /INS/; updates /MKR/, /RMK/,
C                 /STV/, /SCANER/).
C     Errors: KLAIDA(90) if total macro text > 3000 chars;
C             KLAIDA(91) if macro number is out of sequence or repeated.
C=======================================================================
      subroutine READMK
      integer INS, I1, I2, I3, MKR, M1, M2, RMK, NRM, STV
      integer SC1, SC2, SC3
      common /INS/ INS(24), I1, I2, I3
      common /MKR/ MKR(500), M1, M2
      common /RMK/ RMK(250)
      common /NRM/ NRM
      common /STV/ STV
      common /SCANER/ SC1, SC2, SC3
      if (STV .eq. 1) go to 10
      M1 = 0
      M2 = 0
      STV = 1
   10 N1 = SC1
   15 if (SC1 .ge. I3) go to 20
      call SCAN
      if (SC2 .ne. 22) go to 15
      N2 = SC1 - 2
      K = 1
      go to 25
   20 N2 = I3
      K = 0
   25 N3 = N2 - N1 + 1
      N4 = M1 + 1
      if (M1 + N3 .le. 3000) go to 30
      IERR = 90
      go to 60
   30 call RNSYMB(INS, N1, MKR, N4, N3)
      M1 = M1 + N3
      if (K .eq. 1) go to 40
      call GETSTR(IG)
      SC1 = I2
      go to 10
   40 if (M2 + 1 .eq. NRM) go to 50
      IERR = 91
      go to 60
   50 N5 = 2 * NRM - 1
      call RNSYMB(M1, 5, RMK, N5, 2)
      M2 = NRM
      go to 99
   60 call KLAIDA(IERR)
   99 return
      end
