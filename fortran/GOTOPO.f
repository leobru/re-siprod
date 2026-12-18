C=======================================================================
C     GOTOPO - Emit a '*nG' column-positioning command via WRIKOR.
C
C     Formats integer N (1..99) using RASPS+HOWSMB and writes '*<N>G'
C     into the staged *RED card /KORT/.
C
C     Parameters:
C       N (in) - target text column (1-based).
C     Side effects: updates /WHO/, /KORT/.
C=======================================================================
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
