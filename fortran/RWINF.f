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
