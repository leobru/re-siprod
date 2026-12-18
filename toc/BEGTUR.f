C=======================================================================
C     BEGTUR - Initialize the Table of Contents ("TURINYS") buffer.
C
C     Copies current page/line geometry from /STR/, /PAGE/, /REGIM/
C     into /FOR/ and /JAU/, calls BEGPUS for the first TOC page,
C     centers the heading 'TURINYS' at the top, advances F2 by 2, and
C     sets J1=10.
C
C     TOC variant: if *TUR gave a title (/TUR/ TURN > 0 characters in
C     TURT), centers that instead of TURINYS, cut to the column width.
C
C     Parameters: none (reads /STR/, /PAGE/, /REGIM/, /TUR/; updates
C                 /JAU/, /FOR/, /EGO/).
C=======================================================================
      subroutine BEGTUR
      integer J1, J2, E1, E2, F1, F2, F3, F4, F5, F6, F7, F8
      integer STR, IS1, IS2, IS3, PAGE, REGIM, ITUR(2)
      integer TURON, TURN, TURT
      common /TUR/ TURON, TURN, TURT(4)
      common /JAU/ J1, J2
      common /EGO/ E1(8601), E2(4800)
      common /FOR/ F1, F2, F3, F4, F5, F6, F7, F8
      common /STR/ STR(24), IS1, IS2, IS3
      common /PAGE/ PAGE(6)
      common /REGIM/ REGIM(16)
      data ITUR /6HTURINY, 6HS     /
      F1 = 0
      F3 = IS2
      if (REGIM(1) .ne. 1) go to 10
      if (F3 .lt. 70) F3 = F3 + 64
   10 F4 = PAGE(4)
      F5 = PAGE(4) + PAGE(5)
      F6 = IS3 - IS2 + 1
      F7 = IS3 - 4
      F8 = PAGE(6)
      J2 = REGIM(1)
      call BEGPUS
      N2 = F2 * 22 - 21
      if (TURN .gt. 0) go to 20
      N1 = F6 / 2 - 3
      N1 = N1 + F3
      call RNSYMB(ITUR, 1, E2(N2), N1, 7)
      go to 30
   20 L = TURN
      if (L .gt. F6) L = F6
      N1 = F3 + (F6 - L + 1) / 2
      call RNSYMB(TURT, 1, E2(N2), N1, L)
   30 F2 = F2 + 2
      J1 = 10
      return
      end
