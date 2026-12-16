      subroutine WRIKOR(A, N1, N2)
      integer KORT, IK, A, N1, N2, J1, J2, K, L
      common /KORT/ KORT(14), IK
      J1 = N1
      J2 = N2
      K = 0
   10 L = 84 - IK + 1
      if (L .lt. J2) J2 = L
      call RNSYMB(A, J1, KORT, IK, J2)
      K = K + J2
      IK = IK + J2
      if (K .eq. N2) go to 99
      J1 = J1 + J2
      J2 = N2 - K
      call ENDKOR
      go to 10
   99 return
      end
