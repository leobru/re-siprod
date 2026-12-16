      subroutine GOTOPO(N)
      integer W1, W2, N, M, P
      common /WHO/ W1, W2
      data P /6H*G    /
      call WRIKOR(P, 1, 1)
      call RASPS(N, 16, 16, M, 5, 2)
      call HOWSMB(M)
      call WRIKOR(M, W1, W2)
      call WRIKOR(P, 2, 1)
      return
      end
