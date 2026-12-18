C=======================================================================
C     TARPOZ - Locate inter-word gap positions in /STR/
C              (Lithuanian "tarpu pozicijos" = space positions).
C
C     Scans STR(R2..IS3) for runs of at least B1=REGIM(3) consecutive
C     blanks, recording up to 60 packed 1-byte gap positions in B4(10)
C     and their count in B3. Sets R1 to the first non-blank column,
C     B2 to the trailing blank count, and B5=1 if the line ends cleanly
C     on a space (or B5=0 if the last word was split mid-word).
C
C     Parameters: none (reads /STR/, /RAI/ R2, /REGIM/; updates /BEN/,
C                 /RAI/ R1).
C=======================================================================
      subroutine TARPOZ
      integer B1, B2, B3, B4, B5, B6, STR, IS1, IS2, IS3
      integer R1, R2, REGIM, SC1, SC2, SC3, B
      common /BEN/ B1, B2, B3, B4(10), B5, B6
      common /STR/ STR(24), IS1, IS2, IS3
      common /RAI/ R1, R2
      common /REGIM/ REGIM(16)
      common /SCANER/ SC1, SC2, SC3
      data B /6H      /
      B1 = REGIM(3)
      B5 = 0
      B3 = 0
      K1 = 0
      K2 = 0
      I = R2
      M = B
   10 call RSYMB(STR, I, M, 6)
      if (M .ne. B) go to 30
      if (K2 .eq. 0) go to 40
      K1 = K1 + 1
      B2 = K1
      if (K1 .lt. B1) go to 40
      K1 = 0
      B3 = B3 + 1
      if (B3 .gt. 60) go to 99
      call RSYMB(I, 6, B4, B3)
      J = I
   20 J = J + 1
      call RSYMB(STR, J, M, 6)
      if (M .eq. B .and. J .lt. IS3) go to 20
      if (M .ne. B) go to 25
      B2 = B2 + (J - I)
      go to 60
   25 I = J
   30 if (K2 .eq. 0) R1 = I
      K2 = 1
      K1 = 0
   40 I = I + 1
      if (I .le. IS3) go to 10
      if (K2 .eq. 0) go to 60
      if (M .ne. B) go to 99
      if (B2 .ge. B1) go to 60
      if (B6 .ne. B) go to 99
      B3 = B3 + 1
      L = IS3 - B2 + B1
      call RSYMB(L, 6, B4, B3)
   60 B5 = 1
   99 return
      end
