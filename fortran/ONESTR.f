C=======================================================================
C     ONESTR - Estimate line height O3 of the *HCH top node box.
C
C     Temporarily copies the top-node text from /INS/ into /STR/, runs
C     TARPOZ to find word boundaries, simulates greedy word wrapping
C     at width O2-4 to count wrapped lines, sets O3 (9 if single line),
C     and restores /STR/.
C
C     Parameters: none (reads /INS/, /ONE/ O2; updates /ONE/ O3, /BEN/,
C                 /RAI/; preserves /STR/).
C=======================================================================
      subroutine ONESTR
      integer INS, I1, I2, I3, STR, IS1, IS2, IS3, R1, R2
      integer B1, B2, B3, B4, B5, O1, O2, O3, SC1, SC2, SC3, B
      integer ISAV(24)
      common /INS/ INS(24), I1, I2, I3
      common /STR/ STR(24), IS1, IS2, IS3
      common /RAI/ R1, R2
      common /BEN/ B1, B2, B3, B4(10), B5(2)
      common /ONE/ O1, O2, O3
      common /SCANER/ SC1, SC2, SC3
      data B /6H      /
      N1 = I3 - I2
      if (O2 .eq. N1 + 4) go to 50
      O3 = 3
      N2 = IS2
      N3 = IS3
      do 10 I = 1, 24
      ISAV(I) = STR(I)
      STR(I) = INS(I)
   10 continue
      IS2 = I2
      R2 = IS2
      IS3 = I3 - 1
      K = 0
      N4 = O2 - 4
      B5(2) = B
      N5 = IS2
      N6 = 0
      call TARPOZ
      R2 = 0
      IS2 = N2
      IS3 = N3
      do 30 J = 1, B3
      K = K + 1
      call RSYMB(B4, J, N6, 6)
      N1 = N6 - N5
      if (N1 .gt. N4) go to 20
      N5 = N6
      N4 = N4 - N1
      go to 30
   20 O3 = O3 + 1
      N5 = N6 + B1 + 1
      if (K .ne. 1) go to 30
      N5 = N6 - (N1 - O2)
      K = 0
   30 continue
      O3 = O3 + 5
      go to 60
   50 O3 = 9
      return
   60 do 70 I = 1, 24
      STR(I) = ISAV(I)
   70 continue
      return
      end
