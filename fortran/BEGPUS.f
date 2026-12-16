      subroutine BEGPUS
      integer J1, J2, E1, E2, F1, F2, F3, F4, F5, F6, F7, F8, B
      common /JAU/ J1, J2
      common /EGO/ E1(8601), E2(4800)
      common /FOR/ F1, F2, F3, F4, F5, F6, F7, F8
      data B /6H      /
      if (J1 .eq. 10) go to 20
      do 10 I = 1, 4800
      E2(I) = B
   10 continue
   20 F1 = F1 + 1
      N1 = 1
      if (J2 .ne. 1) N1 = 2
      N2 = 4 / N1
      N3 = 0
      if (F1 .gt. N2) call KLAIDA(101)
      if (F1 .ge. 4 - N1) N3 = 2400
      F2 = F4 + N3 + 1
      if (J2 .ne. 1) go to 99
      N4 = (F1 / 2) * 2
      F3 = F3 - 64
      if (N4 .eq. F1) F3 = F3 + 128
   99 return
      end
