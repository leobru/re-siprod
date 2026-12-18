C=======================================================================
C     STAATP - Dispatch *nSTx ESKD Format-A and header/footer commands.
C
C     Matches the character at SC1 in /INS/ against 'APGON':
C       'A' (*nSTA): activate Format A for n pages via STANDA.
C       'P' (*nSTPtext): store running header in TEKST(*,1).
C       'G' (*nSTGtext): store running footer in TEKST(*,2).
C       'O' (*nSTO): schedule return from Format A on next page end.
C       'N' (*nSTN): cancel header (n=1) or footer (n=2).
C     If the character is not in 'APGON', leaves SC1 unchanged so the
C     caller (SPAUD) can treat '*ST' as an unruled table command.
C
C     Parameters:
C       N (in) - numeric prefix from '*nSTx' (0 = all pages for P/G/A).
C     Side effects: updates /STAND/, /TEKST/, /SCANER/, /INS/.
C=======================================================================
      subroutine STAATP(N)
      integer ST1, ST2, ST3, ST4, TEKST, IT1, SC1, SC2, SC3
      integer INS, I1, I2, I3, REGIM, NUST, ARPI, AP, B
      common /STAND/ ST1, ST2, ST3(2), ST4(2)
      common /TEKST/ TEKST(24, 2), IT1(2)
      common /SCANER/ SC1, SC2, SC3
      common /INS/ INS(24), I1, I2, I3
      common /REGIM/ REGIM(16)
      common /NUST/ NUST(10)
      common /ARPI/ ARPI
      data AP, B /6HAPGON , 6H      /
      M1 = B
      M2 = B
      call RSYMB(INS, SC1, M2, 6)
      do 5 I = 1, 5
      J = I
      call RSYMB(AP, I, M1, 6)
      if (M1 .eq. M2) go to 10
    5 continue
      go to 99
   10 SC1 = SC1 + 1
      I1 = SC1
      go to (20, 30, 30, 50, 60), J
   20 ST2 = N
      call STANDA
      go to 99
   30 K = J - 1
      if (N .eq. 0) N = N - 1
      ST3(K) = 10
      ST4(K) = N
      IT1(K) = I3 - SC1
      do 35 I = 1, 24
      TEKST(I, K) = B
   35 continue
      call RNSYMB(INS, SC1, TEKST(1, K), 1, IT1(K))
      SC1 = I3 + 1
      I1 = I3 + 1
      go to 99
   50 if (ST1 .le. 0) go to 99
      ST2 = 1
      go to 99
   60 if (N .gt. 2) N = 1
      ST3(N) = 0
   99 return
      end
