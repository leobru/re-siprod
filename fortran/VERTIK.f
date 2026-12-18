C=======================================================================
C     VERTIK - Space N3 vertical connector columns across width N2.
C
C     Distributes N3 integer column positions evenly starting at N1
C     over span N2 (distributing remainder spaces to the rightmost
C     intervals) and packs each 2-byte column into /VER/, incrementing
C     IV for each position.
C
C     Parameters:
C       N1 (in) - starting column position.
C       N2 (in) - total span width in columns.
C       N3 (in) - number of connector positions to generate (>= 2).
C     Side effects: updates /VER/ (VER, IV).
C=======================================================================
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
