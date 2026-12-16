      subroutine WTBACK
      integer PUS, REGIM, STR, IS1, IS2, IS3, K
      common /PUS/ PUS
      common /REGIM/ REGIM(16)
      common /STR/ STR(24), IS1, IS2, IS3
      if (REGIM(1) .ne. 1) go to 99
      if (PUS .eq. 0 .and. IS2 .lt. 70) go to 99
      if (PUS .eq. 1 .and. IS2 .ge. 70) go to 99
      K = 64
      if (PUS .eq. 0) K = -64
      IS2 = IS2 + K
      IS3 = IS3 + K
      IS1 = IS2
   99 return
      end
