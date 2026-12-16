      subroutine CSTRIN(N1, N2)
      integer W1, W2, N1, N2, M1, M2, P
      common /WHO/ W1, W2
      data P /6H*0MCS /
      call WRIKOR(P, 1, 5)
      call RASPS(N1, 16, 16, M1, 5, 2)
      call HOWSMB(M1)
      call WRIKOR(M1, W1, W2)
      call WRIKOR(P, 6, 1)
      call RASPS(N2, 16, 16, M2, 5, 2)
      call HOWSMB(M2)
      call WRIKOR(M2, W1, W2)
      call ENDKOR
      return
      end
