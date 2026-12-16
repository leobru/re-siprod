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
