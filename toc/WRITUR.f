C=======================================================================
C     WRITUR - Append the current heading line /STR/ to the TOC buffer.
C
C     Initializes TOC via BEGTUR on first call (J1.ne.10), copies
C     STR(IS2..IS3) into E2 at line F2, fills trailing spaces up to F7
C     with leader dots '.', writes current page number ND2 via RASPS,
C     and increments F2.
C
C     TOC variant: when the line within the sheet (F2, less 109 on
C     sheet 2) is past the page bottom F5, continues on the next TOC
C     page via BEGPUS.  The library version calls the missing ENDPUS
C     instead, and only while F2.le.F5.
C
C     Parameters: none (reads /STR/, /NDAB/; updates /EGO/, /FOR/,
C                 /JAU/).
C=======================================================================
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
      N1 = F2
      if (N1 .gt. 109) N1 = N1 - 109
      if (N1 .le. F5) go to 5
      call BEGPUS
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
