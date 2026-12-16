      subroutine FILL(N1, A)
      integer STR, IS1, IS2, IS3, ND1, ND2, ND3, A
      common /STR/ STR(24), IS1, IS2, IS3
      common /NDAB/ ND1, ND2, ND3(2)
      K = N1
   10 L = IS3 - IS1 + 1
      M = K
      if (K .gt. L) M = L
      I = IS1 - 1
      do 20 J = 1, M
      I = I + 1
      call RSYMB(A, 6, STR, I)
   20 continue
      IS1 = IS1 + M
      K = K - M
      if (IS1 .le. IS3) go to 30
      N = ND2
      call ENDSTR
      if (ND2 .eq. N) call BEGSTR
   30 if (K .gt. 0) go to 10
      return
      end
