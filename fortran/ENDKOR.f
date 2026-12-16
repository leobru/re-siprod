      subroutine ENDKOR
      integer E1, E2, E3, E4, KORT, IK, B
      common /EGO/ E1(7200), E2(1400), E3, E4(4800)
      common /KORT/ KORT(14), IK
      data B /6H      /
      if (IK .eq. 1) go to 99
      if (E3 .ge. 100) call KLAIDA(101)
      N = E3 * 14
      do 10 I = 1, 14
      E2(N + I) = KORT(I)
      KORT(I) = B
   10 continue
      IK = 1
      E3 = E3 + 1
   99 return
      end
