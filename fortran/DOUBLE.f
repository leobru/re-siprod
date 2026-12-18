C=======================================================================
C     DOUBLE - Emit plain text slice INS(N1..N2) into /STR/ with wrap.
C
C     Copies characters from INS(N1..N2) into /STR/, inserting
C     REGIM(3)-1 spaces between characters for *nRC letter spacing
C     (unless NUST(5)=10 literal mode). Whenever /STR/ fills past IS3,
C     invokes TAMPYK to wrap/justify when REGIM(12)=1, flushes the line
C     via ENDSTR/BEGSTR, and skips a single following space in INS.
C
C     Parameters:
C       N1 (in)     - start column in INS (1-based).
C       N2 (in/out) - end column in INS (clamped to I3 and scaled by K).
C     Side effects: updates /STR/, /DDR/, /NDAB/, /DAR/ (via TAMPYK).
C=======================================================================
      subroutine DOUBLE(N1, N2)
      integer ND1, ND2, ND3, SC1, SC2, SC3, REGIM, DDR
      integer T1, T2, T3, NUST, STR, IS1, IS2, IS3, INS, I1, I2, I3
      common /NDAB/ ND1, ND2, ND3(2)
      common /SCANER/ SC1, SC2, SC3
      common /REGIM/ REGIM(16)
      common /DDR/ DDR
      common /TAB/ T1(3), T2, T3
      common /NUST/ NUST(10)
      common /STR/ STR(24), IS1, IS2, IS3
      common /INS/ INS(24), I1, I2, I3
  100 format(  '  DUBLIUOJU',10I6)
      M1 = SC1
      K = REGIM(3)
      if (NUST(5) .eq. 10) K = 1
      if (N2 .gt. I3) N2 = I3
      M2 = N2
      N2 = (N2 - N1) * (K - 1) + N2
      DDR = N1
      if (N2 .lt. N1) return
      N4 = N2
   15 N5 = N4 - DDR + 1
      go to 25
   20 N5 = N4 - (DDR - 1) * (K - 1) - DDR + 1
   25 N6 = IS3 - IS1 + 1
   26 N7 = N5
      if (N5 .gt. N6) N7 = N6
      M3 = 0
      if (N7 .ne. N6) go to 30
   30 if (K .eq. 1) go to 40
      I = 1
   35 call RSYMB(INS, DDR, STR, IS1)
      I = I + K
      IS1 = IS1 + K
      DDR = DDR + 1
      if (I .gt. N7) go to 45
      go to 35
   40 call RNSYMB(INS, DDR, STR, IS1, N7)
      IS1 = IS1 + N7
      DDR = DDR + N7
   45 if (IS1 .le. IS3) go to 55
      if (REGIM(12) .eq. 1) call TAMPYK
      M4 = ND2
      call ENDSTR
      if (ND2 .eq. M4) call BEGSTR
      M5 = SC1
      SC1 = DDR
      call SCAN
      if (SC2 .eq. 8) DDR = DDR + 1
      SC1 = M5
   55 if (DDR .le. M2) go to 20
      if (T2 .ne. 0) go to 99
      if (IS1 .eq. IS2 .or. NUST(2) .ne. 1) go to 99
      if (DDR .lt. I3) go to 99
      M4 = ND2
      call ENDSTR
      if (ND2 .eq. M4) call BEGSTR
   99 return
      end
