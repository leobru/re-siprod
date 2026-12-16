      subroutine WRITUR
      integer J1, J2, E1, E2, F1, F2, F3, F4, F5, F6, F7, F8
      integer STR, IS1, IS2, IS3, ND1, ND2, ND3, DOT, B
      common /JAU/ J1, J2
      common /EGO/ E1(8601), E2(4800)
      common /FOR/ F1, F2, F3, F4, F5, F6, F7, F8
      common /STR/ STR(24), IS1, IS2, IS3
      common /NDAB/ ND1, ND2, ND3(2)
      data DOT, B /6H......, 6H      /
      if (J1 .ne. 10) call BEGTUR
      if (F2 .gt. F5) go to 5
      call ENDPUS
    5 N1 = F2 * 22 - 21
      call RNSYMB(STR, IS2, E2(N1), F3, F6)
      M1 = 0
      call RSYMB(B, 1, M1, 6)
      M2 = 0
      I = F7
   10 call RSYMB(E2(N1), I, M2, 6)
      if (M2 .ne. M1) go to 20
      call RSYMB(DOT, 1, E2(N1), I)
      I = I - 1
      go to 10
   20 if (I .eq. F7) go to 30
      N2 = F7 + 1
      call RASPS(ND2, 16, 16, E2(N1), N2, 3)
   30 F2 = F2 + 1
      return
      end
