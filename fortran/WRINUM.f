      subroutine WRINUM(K)
      integer NUM, IN1, IN2, K1, K2, K3, O1, O2, O3, W1, W2, P
      common /NUM/ NUM(2), IN1, IN2
      common /KOMA/ K1(2), K2(5), K3
      common /ONE/ O1, O2, O3
      common /WHO/ W1, W2
      data P /6H*2/*G./
      N1 = IN1
      if (K .ne. 0) N1 = IN1 + 2
      N2 = O2 - N1 - 3
      call WRIKOR(K3, 1, 1)
      call RASPS(N2, 16, 16, M, 5, 2)
      call HOWSMB(M)
      call WRIKOR(M, W1, W2)
      call WRIKOR(P, 5, 1)
      W1 = 12 - IN1 + 1
      call WRIKOR(NUM, W1, IN1)
      if (K .eq. 0) go to 99
      call WRIKOR(P, 6, 1)
      call WRIKOR(K1, K, 1)
   99 return
      end
