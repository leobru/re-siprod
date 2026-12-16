      subroutine VIAPUZ
      integer ST1, ST2, ST3, ST4, TEKST, IT1, ND1, ND2, ND3
      integer STR, IS1, IS2, IS3, PUFOR
      common /STAND/ ST1, ST2, ST3(2), ST4(2)
      common /TEKST/ TEKST(48), IT1(2)
      common /NDAB/ ND1, ND2, ND3(2)
      common /STR/ STR(24), IS1, IS2, IS3
      common /PUFOR/ PUFOR(7)
      N1 = PUFOR(2)
      N2 = ND1
      N3 = IS3
      N4 = PUFOR(7)
      if (ST3(1) .eq. 0) go to 20
      if (PUFOR(4) .le. 2) go to 20
      if (N1 .lt. IT1(1)) go to 20
      ND1 = PUFOR(4) - 2
      if (ST1 .ne. 10) ND1 = PUFOR(4)
      if (ND1 .lt. 3) ND1 = 3
      IS2 = (N1 - IT1(1)) / 2 + N4
      IS3 = IS2 + IT1(1) - 1
      call RNSYMB(TEKST, 1, STR, IS2, IT1(1))
      call TOPAGE
      ST4(1) = ST4(1) - 1
      if (ST4(1) .eq. 0) ST3(1) = 0
   20 if (ST3(2) .eq. 0) go to 30
      if (N1 .lt. IT1(2)) go to 30
      if (PUFOR(6) .le. 2) go to 30
      ND1 = PUFOR(4) + PUFOR(5) + 2
      IS2 = (N1 - IT1(2)) / 2 + N4
      IS3 = IS2 + IT1(2) - 1
      call RNSYMB(TEKST(25), 1, STR, IS2, IT1(2))
      call TOPAGE
      ST4(2) = ST4(2) - 1
      if (ST4(2) .eq. 0) ST3(2) = 0
   30 ND1 = N2
      IS3 = N3
      IS2 = N4
      return
      end
