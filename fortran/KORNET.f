      subroutine KORNET(N, M)
      integer INS, I1, I2, I3, SC1, SC2, SC3, N, M, I, K
      common /INS/ INS(24), I1, I2, I3
      common /SCANER/ SC1, SC2, SC3
      SC1 = N
      do 10 I = N, I3
      call SCAN
      if (SC2 .ne. 8) go to 20
   10 continue
      call GETSTR(K)
      M = I2
      return
   20 M = SC1 - 1
      return
      end
