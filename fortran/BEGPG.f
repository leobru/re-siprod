C=======================================================================
C     BEGPG - Begin a new page in the sheet image buffer /EGO/.
C
C     Increments page number ND2, snapshots /PAGE/ into /PUFOR/, and
C     computes the left/right text columns IS2..IS3 (adding +64 on
C     even 2-up pages). Clears E1 when starting a fresh sheet (unless
C     APJ=10 or inside a table). Draws the optional rectangular page
C     frame (dots/dashes/bars when REGIM(8)=0) and centered '- n -'
C     page number (when REGIM(5)=1), then positions ND1=P4+1 and calls
C     BEGSTR (and WTBACK when inside a table).
C
C     Parameters: none (updates /NDAB/, /STR/, /PUFOR/, /STAND/, /DYD/,
C                 /EGO/, /PUS/).
C=======================================================================
      subroutine BEGPG
      integer ND1, ND2, ND3, ND4, STR, IS1, IS2, IS3
      integer COMTIT, IC1, NUST, D1, D2, D3, PUFOR
      integer ST1, ST2, L1, L2, L3, SEK, PUS, APJ
      integer E1, E2, E3, E4, P1, P2, P3, P4, P5, P6, REGIM
      integer DSH, VBR, DOT, B
      common /NDAB/ ND1, ND2, ND3, ND4
      common /STR/ STR(24), IS1, IS2, IS3
      common /COMTIT/ COMTIT(12), IC1
      common /NUST/ NUST(10)
      common /DYD/ D1, D2, D3
      common /PUFOR/ PUFOR(7)
      common /STAND/ ST1, ST2(5)
      common /LYG/ L1, L2, L3(4)
      common /SEK/ SEK(4)
      common /PUS/ PUS
      common /APJ/ APJ
      common /EGO/ E1(2400), E2(2400), E3(2400), E4(6201)
      common /PAGE/ P1, P2, P3, P4, P5, P6
      common /REGIM/ REGIM(16)
      data DSH, VBR, DOT, B /6H------, 6HIIIIII, 6H......, 6H      /
  200 format('   PUSLAPIS  ',10I8)
  100 format(1H1)
      ND1 = 0
      M1 = P4 / 2
      ND2 = ND2 + 1
      PUFOR(1) = P1
      PUFOR(2) = P2
      PUFOR(3) = P3
      PUFOR(4) = P4
      PUFOR(5) = P5
      PUFOR(6) = P6
      M2 = 2400
      M3 = ND2 / 2
    5 if (ND2 .gt. D2 .and. NUST(2) .eq. 1) D2 = ND2
      if (REGIM(1) .eq. 1) go to 20
      print 100
      K = 0
      if (M3 * 2 .ne. ND2) K = 1
      if (REGIM(4) .eq. 1) go to 10
   10 if (REGIM(6) .eq. 1) go to 20
      if (REGIM(5) .ne. 1) go to 80
      if (K .eq. 0) go to 10
      N1 = (IS3 - IS2 - IC1) / 2 + IS2
      call RNSYMB(COMTIT, 1, STR, N1, IC1)
      call ENDSTR
      call BEGSTR
      go to 80
   20 N2 = IS2
      N3 = IS3
      IS2 = P1 + 1
      if (M3 * 2 .ne. ND2 .or. REGIM(1) .eq. 10) go to 25
      IS2 = IS2 + 64
      if (ST1 .eq. 1) go to 25
      go to 35
   25 if (ST1 .eq. 1) ST1 = 0
      if (APJ .eq. 10 .or. NUST(2) .eq. 1) go to 35
      do 30 I = 1, M2
      E1(I) = B
   30 continue
   35 PUFOR(7) = IS2
      if (NUST(2) .ne. 1) go to 40
      if (SEK(4) .eq. 0) go to 40
      if (APJ .eq. 10) go to 40
      go to 80
   40 IS3 = IS2 + P2 - 1
      if (REGIM(8) .ne. 0) go to 65
      N4 = IS2 - 3
      N5 = IS3 + 2
      N6 = (P4 + P5 + 2) * 22
      if (ST1 .ne. 10) go to 45
      N4 = IS2 - P1 + 1
      N5 = IS3 + P3 - 1
      N6 = (P4 + P5 + P6 - 1) * 22
   45 N7 = N6 - 21
      N8 = N4 - 1
      do 60 I = 1, 2
      if (ST1 .eq. 10) go to 50
      N9 = N6 * (I - 1) + (P4 - 3) * (2 - I) * 22 + 1
      N8 = (P2 + 6) * (I - 1) + N8
      go to 52
   50 N9 = N6 * (I - 1) + 1
      N8 = (P1 + P2 + P3 - 1) * (I - 1) + N8
   52 call RSYMB(DOT, 6, E1(N9), N4 - 1)
      call RSYMB(DOT, 6, E1(N9), N5 + 1)
      do 54 J = N4, N5
      call RSYMB(DSH, 6, E1(N9), J)
   54 continue
      N10 = (P4 - 2) * 22 + 1
      if (ST1 .eq. 10) N10 = 23
      do 56 L = N10, N7, 22
      call RSYMB(VBR, 6, E1(L), N8)
   56 continue
   60 continue
   65 if (REGIM(5) .ne. 1) go to 80
      M2 = (IS3 - IS2) / 2 - 2
      N11 = (P4 - 2) * 22 + 1
      if (ST1 .eq. 10) N11 = 23
      N12 = 6
      N13 = P2 / 2 + IS2 - 3
      do 70 II = 1, 2
      call RSYMB(DSH, N12, E1(N11), N13)
      N13 = N13 + 5
   70 continue
      N13 = N13 - 9
      N14 = 3
      N15 = 10
      call RASPS(ND2, N15, N15, E1(N11), N13, N14)
   80 if (APJ .eq. 10) go to 99
      if (NUST(2) .eq. 1) go to 85
      call BEGSTR
      ND1 = P4 + 1
      go to 99
   85 IS2 = N2
      IS3 = N3
      IS1 = IS2
      PUS = SEK(3)
      call WTBACK
      call BEGSTR
      ND1 = P4 + 1
   99 return
      end
