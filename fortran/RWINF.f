C=======================================================================
C     RWINF - Test and set bit INF2 in bitmask word INF1.
C
C     Reads 1-based bit INF2 of INF1 via assembly function IBIT:
C     returns the prior bit value (0 or 1) in INF3, and sets the bit
C     to 1 via RWBIT if it was 0. No-op if INF2 <= 0.
C
C     Parameters: none (reads/updates /INF/: INF1, INF2, INF3).
C=======================================================================
      subroutine RWINF
      integer INF1, INF2, INF3, K, L
      common /INF/ INF1, INF2, INF3
      if (INF2 .le. 0) go to 20
      K = IBIT(INF1, INF2)
      if (K .eq. 1) go to 10
      L = 1
      call RWBIT(L, L, INF1, INF2)
      INF3 = 0
      go to 20
   10 INF3 = 1
   20 return
      end
