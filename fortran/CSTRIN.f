C=======================================================================
C     CSTRIN - Emit a '*0MCS N1 N2' margin command card via WRIKOR.
C
C     Formats N1 (left margin) and N2 (text width) with RASPS+HOWSMB,
C     writes '*0MCS<N1> <N2>' into /KORT/, and flushes via ENDKOR.
C
C     Parameters:
C       N1 (in) - left margin offset (1-based).
C       N2 (in) - line text width in columns.
C     Side effects: updates /WHO/, /KORT/, /EGO/.
C=======================================================================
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
