C=======================================================================
C     WRINUM - Emit a right-aligned node number inside an *HCH box.
C
C     Emits '*<N2>G<NUM>' (if K=0, top node) or '*<N2>G<NUM>.<K>' (if
C     K>0, K-th child node) positioned near the right edge of a box of
C     width O2.
C
C     Parameters:
C       K (in) - 0 for top node, or 1..9 for child node index.
C     Side effects: updates /WHO/, /KORT/.
C=======================================================================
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
