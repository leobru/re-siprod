C=======================================================================
C     WRIHOR - Emit the horizontal connector bar ('---') in *HCH.
C
C     Writes '*<N2>G*<N1>C-*/' where N2 = PAGE(2)/6+1 and
C     N1 = PAGE(2) - PAGE(2)/3, spanning two-thirds of the page width.
C
C     Parameters: none (reads /PAGE/, /KOMA/; updates /WHO/, /KORT/).
C=======================================================================
      subroutine WRIHOR
      integer PAGE, NUM, IN1, IN2, K1, K2, K3, W1, W2, P
      common /PAGE/ PAGE(6)
      common /NUM/ NUM(2), IN1, IN2
      common /KOMA/ K1(2), K2(5), K3
      common /WHO/ W1, W2
      data P /6HC-*/  /
      N1 = PAGE(2) - PAGE(2) / 3
      N2 = PAGE(2) / 6 + 1
      call WRIKOR(K3, 1, 1)
      call RASPS(N2, 8, 8, M1, 5, 2)
      call HOWSMB(M1)
      call WRIKOR(M1, W1, W2)
      call WRIKOR(K2, 4, 1)
      call WRIKOR(K3, 1, 1)
      call RASPS(N1, 16, 16, M2, 5, 2)
      call HOWSMB(M2)
      call WRIKOR(M2, W1, W2)
      call WRIKOR(P, 1, 4)
      return
      end
