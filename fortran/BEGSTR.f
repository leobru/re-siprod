      subroutine BEGSTR
      integer REGIM, FORMA, NUST, STR, IS1, IS2, IS3
      integer DAR, ID1, R1, R2, ND1, ND2, ND3, ND4
      common /REGIM/ REGIM(16)
      common /FORMA/ FORMA(16)
      common /NUST/ NUST(10)
      common /STR/ STR(24), IS1, IS2, IS3
      common /DAR/ DAR(24), ID1
      common /RAI/ R1, R2
      common /NDAB/ ND1, ND2, ND3, ND4
      if (NUST(2) .eq. 1) go to 30
      NUST(3) = NUST(3) - 1
      if (REGIM(9) .eq. 1) go to 10
      if (NUST(3) .ge. 0 .or. NUST(4) .eq. 0) go to 10
      FORMA(11) = FORMA(3)
      FORMA(12) = FORMA(4)
      REGIM(9) = 1
   10 if (FORMA(11) .lt. FORMA(3)) call KLAIDA(30)
      M = ND2 / 2
      IS2 = FORMA(11) + 1
      if (REGIM(1) .eq. 10) go to 20
      if (M * 2 .eq. ND2) IS2 = IS2 + 64
   20 IS3 = IS2 + FORMA(12) - 1
   30 ND1 = ND1 + 1
      if (ID1 .ne. 0) call RNSYMB(DAR, 1, STR, IS2, ID1)
      K = REGIM(3)
      if (NUST(5) .eq. 10) K = 1
      if (ID1 .eq. 0) K = 1
      IS1 = IS2 + ID1 + K - 1
      R2 = IS1
      ID1 = 0
      return
      end
