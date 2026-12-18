C=======================================================================
C     GETSTR - Read the next input card into /INS/ and find bounds.
C
C     When RUSIS=0, reads a punched card (72 significant chars) via
C     READ 100. When RUSIS.ne.0, pops the next 14-word (84-char) card
C     from the generated queue E2 in /EGO/, resetting E3 and NUSTA
C     when the queue empties. Trims trailing/leading blanks to set:
C       I1 = 1, I2 = first non-blank col, I3 = col after last non-blank
C       (or 72 when col 72 is non-blank on card input).
C
C     Parameters:
C       IG - dummy argument (unused).
C     Side effects: updates /INS/, /NUSTA/, /EGO/ (E3).
C=======================================================================
      subroutine GETSTR(IG)
      integer E1, E2, E3, E4, NUSTA, RUSIS, INS, I1, I2, I3
      common /EGO/ E1(7200), E2(1400), E3, E4(4800)
      common /NUSTA/ NUSTA
      common /RUSIS/ RUSIS
      common /INS/ INS(24), I1, I2, I3
      data K0, KB /0B, 40B/
  100 format(13A6,A2)
  200 format(2X,12A6)
      if (RUSIS .eq. 0) go to 20
      if (NUSTA .eq. 10) go to 5
      NUSTA = 10
      N1 = 0
      N2 = 0
    5 do 10 I = 1, 14
      J = N1 + I
      INS(I) = E2(J)
   10 continue
      N1 = N1 + 14
      N2 = N2 + 1
      if (N2 .eq. E3) E3 = 0
      if (E3 .eq. 0) NUSTA = 0
      go to 30
   20 read 100, (INS(K), K = 1, 14)
   30 I1 = 1
      I2 = 1
      N3 = 84
      if (RUSIS .eq. 0) N3 = 72
      I3 = N3
      M = K0
      do 40 K = 1, N3
      call RSYMB(INS, I3, M, 6)
      if (M .ne. KB) go to 45
      I3 = I3 - 1
   40 continue
   45 do 50 K = 1, N3
      call RSYMB(INS, K, M, 6)
      if (M .ne. KB) go to 55
      I2 = I2 + 1
   50 continue
   55 if (I3 .ne. 72 .or. RUSIS .ne. 0) I3 = I3 + 1
      return
      end
