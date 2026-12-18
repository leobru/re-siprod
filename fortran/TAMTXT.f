C=======================================================================
C     TAMTXT - Split trailing partial word and justify text in /STR/
C              (Lithuanian "tampyti teksta" = stretch text).
C
C     If B5.ne.1 (line ended mid-word), moves the trailing partial word
C     after the last gap B4(B3) into carry-over buffer /DAR/ (length
C     ID1) for BEGSTR to prepend to the next line. Then distributes the
C     resulting slack spaces evenly across the B3-1 inter-word gaps
C     (putting extra spaces toward the right end) into ISAV and copies
C     the justified line back into /STR/.
C
C     Parameters: none (reads /BEN/, /RAI/; updates /STR/, /DAR/).
C=======================================================================
      subroutine TAMTXT
      integer B1, B2, B3, B4, B5, STR, IS1, IS2, IS3
      integer DAR, ID1, R1, R2, B, ISAV(24)
      common /BEN/ B1, B2, B3, B4(10), B5
      common /STR/ STR(24), IS1, IS2, IS3
      common /DAR/ DAR(24), ID1
      common /RAI/ R1, R2
      data B /6H      /
      if (B5 .eq. 1) go to 20
      N1 = 0
      call RSYMB(B4, B3, N1, 6)
      N2 = IS3 - N1
      N3 = N1 + 1
      N4 = N2
      N5 = IS3
      M = B
   10 call RSYMB(STR, N3, M, 6)
      if (M .ne. B) go to 12
      N3 = N3 + 1
      N4 = N4 - 1
      go to 10
   12 call RSYMB(STR, N5, M, 6)
      if (M .ne. B) go to 15
      N4 = N4 - 1
      N5 = N5 - 1
      go to 12
   15 call RNSYMB(STR, N3, DAR, 1, N4)
      ID1 = N4
   20 N6 = B2
      if (B5 .ne. 1) N6 = N2 + B1
      N7 = N6
      if (B3 .ne. 1) N7 = N7 / (B3 - 1)
      N8 = N6 - N7 * (B3 - 1)
      N9 = B3 - N8 + 1
      K1 = 0
      K2 = R1
      K3 = 0
      do 25 I = 1, 24
      ISAV(I) = B
   25 continue
      N10 = R1 - IS2
      call RNSYMB(STR, IS2, ISAV, IS2, N10)
      do 40 J = 1, B3
      call RSYMB(B4, J, K3, 6)
      K3 = K3 - B1
      N11 = K3 - K2 + 1
      if (J .ge. N9) K1 = K1 + 1
      N12 = N7 * (J - 1) + K2 + K1
      if (J .eq. B3) N12 = IS3 - N11 + 1
      if (J .eq. 1) N12 = K2
      call RNSYMB(STR, K2, ISAV, N12, N11)
      K2 = 2 * B1 + K3
   40 continue
      do 50 L = 1, 24
      STR(L) = ISAV(L)
   50 continue
      return
      end
