C=======================================================================
C     WRIMAK - Look up macro NRM bounds in /RMK/ for expansion (*nM).
C
C     Validates NRM <= M2 (number of defined macros), extracts the
C     previous macro's end offset (0 if NRM=1) and macro NRM's end
C     offset from 2-byte entries in /RMK/, and returns the 1-based
C     start..end character range in /VIE/ (V1..V2).
C
C     Parameters: none (reads /NRM/, /MKR/, /RMK/; updates /VIE/).
C     Errors: KLAIDA(92) if macro NRM has not been defined.
C=======================================================================
      subroutine WRIMAK
      integer MKR, M1, M2, RMK, NRM, V1, V2
      common /MKR/ MKR(500), M1, M2
      common /RMK/ RMK(250)
      common /NRM/ NRM
      common /VIE/ V1, V2
      if (NRM .le. M2) go to 10
      IERR = 92
      go to 30
   10 K1 = NRM * 2 - 1
      K2 = K1 - 2
      V1 = 0
      V2 = 0
      if (NRM .ne. 1) go to 15
      go to 20
   15 call RNSYMB(RMK, K2, V1, 5, 2)
   20 call RNSYMB(RMK, K1, V2, 5, 2)
      V1 = V1 + 1
      go to 99
   30 call KLAIDA(IERR)
   99 return
      end
