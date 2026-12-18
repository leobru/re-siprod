C=======================================================================
C     NUSTA - Initialize or recompute active page geometry and modes
C             (Lithuanian "nustatyti" = to set/configure).
C
C     Derives /FORMA/ and /PAGE/ from /LOL/, applying wide mode
C     (REGIM(1)=10 -> text width 120) and custom *MCP dimensions
C     (REGIM(10)=10 -> centered NUST(6) x NUST(7)). On first call
C     (NUST(1).ne.10), initializes /REGIM/ to defaults, calls FIRCAR
C     to honor first-card directives, blanks /STR/ (128 cols), and
C     calls BEGPG to start page 1.
C
C     Parameters: none (updates /FORMA/, /PAGE/, /REGIM/, /LOL/,
C                 /NUST/, /STR/, /NDAB/).
C=======================================================================
      subroutine NUSTA
      integer FORMA, REGIM, PAGE, STR, IS1, IS2, IS3
      integer SC1, SC2, SC3, INS, I1, I2, I3, ARPI
      integer ND1, ND2, ND3, NUST, FOP, BLO, LOL, B, IR(16)
      common /FORMA/ FORMA(16)
      common /REGIM/ REGIM(16)
      common /PAGE/ PAGE(6)
      common /STR/ STR(24), IS1, IS2, IS3
      common /SCANER/ SC1, SC2, SC3
      common /INS/ INS(24), I1, I2, I3
      common /ARPI/ ARPI
      common /NDAB/ ND1, ND2, ND3(2)
      common /NUST/ NUST(10)
      common /FOP/ FOP
      common /BLO/ BLO
      common /LOL/ LOL(16)
      data B /6H      /
      data IR /1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1/
      data LOL /64,66,5,56,3,3,60,3,64,66,5,56,3,3,60,3/
      LOL(4) = 56
      LOL(12) = 56
      IR(1) = 1
      N1 = 0
      if (REGIM(1) .ne. 10) go to 10
    5 LOL(4) = 120
      LOL(12) = 120
      IR(1) = 10
      N1 = 32
   10 if (REGIM(10) .ne. 10) go to 20
      LOL(3) = -NUST(6) / 2 + 36 + N1
      LOL(4) = NUST(6) - 7
      LOL(5) = 64 - (LOL(3) + LOL(4))
      if (REGIM(1) .eq. 10) LOL(5) = LOL(5) + 64
      LOL(6) = -NUST(7) / 2 + 36
      LOL(7) = NUST(7) - 6
      LOL(8) = 66 - (LOL(6) + LOL(7))
      do 15 I = 3, 8
      LOL(I + 8) = LOL(I)
   15 continue
   20 if (REGIM(9) .eq. 1 .or. NUST(1) .ne. 10) go to 25
      LOL(11) = FORMA(11)
      LOL(12) = FORMA(12)
   25 do 30 I = 1, 16
      FORMA(I) = LOL(I)
   30 continue
      if (NUST(1) .eq. 10) go to 40
      do 35 I = 1, 16
      REGIM(I) = IR(I)
   35 continue
   40 J = 3
      do 45 I = 1, 6
      PAGE(I) = FORMA(J)
      J = J + 1
   45 continue
      if (NUST(1) .eq. 10) go to 60
      K = 10
      call FIRCAR
      if (NUST(1) .eq. 10) go to 60
      NUST(1) = 10
      if (NUST(8) .ne. 0) NUST(8) = NUST(8) - 1
      if (REGIM(1) .eq. 10) go to 5
      if (REGIM(10) .eq. 10) go to 10
   60 if (K .ne. 10) go to 99
      K = 0
      do 70 J = 1, 128
      call RSYMB(B, 1, STR, J)
   70 continue
      if (ND2 .lt. 1) ND2 = 0
      call BEGPG
   99 return
      end
