      subroutine VERTIK(N1, N2, N3)
      integer VER, IV
      common /VER/ VER(4), IV
      L1 = N2 - N3
      L2 = L1 / (N3 - 1)
      L3 = L1 - L2 * (N3 - 1)
      L4 = N3 - L3
      L5 = N1
      L6 = 0
      do 10 I = 1, N3
      IV = IV + 1
      L7 = 2 * IV - 1
      call RNSYMB(L5, 5, VER, L7, 2)
      if (I .eq. L4) L6 = 1
      L5 = L5 + L2 + L6 + 1
   10 continue
      return
      end
