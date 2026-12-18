C=======================================================================
C     WRIVER - Compute child x-centers and emit *HCH vertical drops.
C
C     Calls VERTIK to evenly space IN2 child-box center columns across
C     the horizontal bar (splitting around CEN when IN2 is odd so the
C     middle child aligns with the top stem), storing them in /VER/,
C     and emits '*2(*<x1>GI*<x2>GI...*/)' for the 2-line drops.
C
C     Parameters: none (reads /PAGE/, /NUM/, /KOMA/, /CEN/; updates
C                 /VER/, /WHO/, /KORT/, /EGO/).
C=======================================================================
      subroutine WRIVER
      integer VER, IV1, PAGE, W1, W2, NUM, IN1, IN2
      integer K1, K2, K3, CEN, P1, P2
      common /VER/ VER(4), IV1
      common /PAGE/ PAGE(6)
      common /WHO/ W1, W2
      common /NUM/ NUM(2), IN1, IN2
      common /KOMA/ K1(2), K2(5), K3
      common /CEN/ CEN
      data P1, P2 /6HGI*/) , 6H*2(*  /
      N1 = PAGE(2) / 6 + 1
      N2 = -PAGE(2) / 3 + PAGE(2)
      M1 = 0
      IV1 = 0
      M2 = 0
      M3 = 0
      M4 = IN2 / 2
      M5 = 0
      if (M4 * 2 .eq. IN2) M5 = 1
      call ENDKOR
      call WRIKOR(P2, 1, 4)
      N3 = N1
      N4 = N2
      N5 = IN2
      if (M5 .eq. 1) go to 10
      N4 = CEN - N1 + 1
      N5 = IN2 / 2 + 1
   10 M3 = M3 + 1
      call VERTIK(N3, N4, N5)
      do 40 I = 1, N5
      if (I .eq. 1 .and. M3 .eq. 2) go to 40
      M1 = M1 + 1
      N6 = 2 * M1 - 1
      call RNSYMB(VER, N6, M2, 5, 2)
      call RASPS(M2, 16, 16, M6, 5, 2)
      call HOWSMB(M6)
      call WRIKOR(M6, W1, W2)
      W2 = 3
      W1 = 1
      if (I .ne. N5) go to 30
      if (M3 .eq. 1 .and. M5 .ne. 1) go to 30
      call WRIKOR(P1, 1, 2)
      W2 = 3
      W1 = 3
   30 call WRIKOR(P1, W1, W2)
   40 continue
      if (M3 .ne. 1 .or. M5 .eq. 1) go to 99
      N3 = CEN
      N4 = N1 + N2 - CEN
      IV1 = IV1 - 1
      go to 10
   99 return
      end
