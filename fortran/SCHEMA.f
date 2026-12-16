      subroutine SCHEMA
      integer BLO, RUSIS, INS, INS1, INS2, INS3, NUSTA
      integer EGO1, EGO2, EGO3, EGO4, NDAB1, NDAB2, NDAB3
      integer TXT1, TXT2, PAGE, STR1, STR2, STAND1, STAND2
      integer STANN, STV, MKR1, MKR2, MKR3, SCAN1, SCAN2, SCAN3
      integer NUST, REGIM, FOP, RPT, GOT, FIN
      integer IG(14), M1(12), M2(12), M3(8), T1(4), T2(2)
      integer BL, S1, S2
      dimension IV43(1)
      common /BLO/ BLO
      common /RUSIS/ RUSIS
      common /INS/ INS(24), INS1, INS2, INS3
      common /NUSTA/ NUSTA
      common /EGO/ EGO1(7200), EGO2(1400), EGO3, EGO4(4800)
      common /NDAB/ NDAB1, NDAB2, NDAB3(2)
      common /TXT/ TXT1(3), TXT2
      common /PAGE/ PAGE(6)
      common /STR/ STR1(24), STR2(3)
      common /STAND/ STAND1, STAND2(5)
      common /STANN/ STANN
      common /STV/ STV
      common /MKR/ MKR1(500), MKR2, MKR3
      common /SCANER/ SCAN1, SCAN2, SCAN3
      common /NUST/ NUST(10)
      common /REGIM/ REGIM(16)
      common /FOP/ FOP
      common /RPT/ RPT
      common /GOT/ GOT
      common /FIN/ FIN
      data BL, S1, S2 /6H      , 6H*0STA , 6H*RG*RU/
      data M1 /34,61,33,3,60,3,8,67,4,6,60,4/
      data M2 /17,95,16,16,35,15,12,104,12,15,40,15/
      data T1 /6H*0MCP1,6H02 41 ,6H*0MCP1,6H12 48 /
      data T2 /6H*0MCP6,6H8 66  /
      data M3 /6H*HCH  ,6H*IPO  ,6H*NOT  ,6H*RED  ,
     1         6H*SUB  ,6H*END  ,6H*REP  ,6H*STA  /
      data BL /6H      /
      do 10 I = 1, 16
      REGIM(I) = 1
   10 continue
      REGIM(1) = 10
      do 20 J = 1, 24
      INS(J) = BL
   20 continue
      FOP = 0
      RPT = 0
      K33 = 0
      SCAN1 = 1
      INS3 = 0
      RUSIS = 0
      GOT = 0
      call START
   30 GOT = GOT + 1
      K34 = 0
      if (SCAN1 .lt. INS3) go to 40
      call GETSTR(IG)
      SCAN1 = INS2
   40 call SCAN
      if (SCAN2 .eq. 8 .and. SCAN1 .le. INS3) go to 40
      K35 = BL
      BLO = 0
      call RNSYMB(INS, SCAN1 - 1, K35, 1, 4)
      do 50 I = 1, 8
      BLO = BLO + 1
      if (K35 .eq. M3(I)) go to 60
   50 continue
      call KLAIDA(100)
   60 SCAN1 = SCAN1 + 3
      if (BLO .ne. 8) go to 70
      STANN = 10
      GOT = GOT - 1
      go to 30
   70 if (BLO .ne. 7) go to 90
      K36 = BL
   75 if (SCAN1 .ge. INS3) go to 85
      call SCAN
      if (SCAN2 .eq. 8) go to 75
      if (SCAN2 .ne. 19) go to 85
      K37 = SCAN1 - 1
      call SYTINT(INS, K37, K33)
      SCAN1 = K37
      if (K33 .gt. 10) K33 = 10
      RPT = K33
      SCAN1 = SCAN1 + 1
   85 SCAN1 = SCAN1 - 1
      GOT = GOT - 1
      go to 30
   90 if (FOP .ne. 3 .or. BLO .eq. 4) go to 100
      call GOSTAS
      NUST(1) = 0
  100 if (BLO .eq. 4) GOT = 0
      if (BLO .eq. 4 .or. BLO .eq. 6) go to 170
      if (FOP .ne. 3) go to 110
      K40 = PAGE(4) + PAGE(5)
      if (NDAB1 .lt. K40) call TOPAGE
      TXT2 = 10
      call ENDPG
      TXT2 = 0
  110 if (GOT .eq. 1) call WRIKOR(S2, 1, 6)
      if (BLO .eq. 3 .or. BLO .eq. 5) go to 140
      if (FOP .eq. 1) go to 170
      STAND1 = 0
      K41 = 1
      if (STANN .eq. 10) K41 = 13
      call WRIKOR(T1, K41, 11)
      K41 = K41 / 2
      FOP = 1
      do 130 I = 1, 6
      K42 = I + K41
      PAGE(I) = M2(K42)
  130 continue
      go to 170
  140 if (FOP .eq. 2 .and. BLO .ne. 5) go to 170
      K41 = 0
      if (STANN .ne. 10) go to 145
      call WRIKOR(S1, 1, 5)
      K41 = 6
      go to 150
  145 call WRIKOR(T2, 1, 12)
  150 if (BLO .ne. 5) go to 155
      if (FOP .eq. 0 .or. FOP .eq. 3) go to 155
      call WRIKOR(T1, 1, 1)
      call WRIKOR(T1, 5, 1)
  155 call ENDKOR
      FOP = 2
      do 160 I = 1, 6
      K42 = I + K41
      PAGE(I) = M1(K42)
  160 continue
  170 go to (171, 172, 173, 174, 175, 176), BLO
  171 call LOADGO(6HWRITEH)
      SCAN1 = INS3 + 1
      go to 180
  172 call LOADGO(6HWRIIPO)
      go to 180
  173 call LOADGO(6HNOTFOR)
      go to 180
  174 if (FOP .eq. 3) go to 1745
      NUST(1) = 0
      REGIM(1) = 0
      REGIM(10) = 1
      call GOSTAS
      if (FOP .eq. 0 .or. FOP .eq. 3) go to 1745
      call ENDPG
      do 1742 I = 1, 2400
      EGO1(I) = BL
 1742 continue
 1745 call REDTXT
      go to 185
  175 STV = 0
      MKR3 = 0
      call LOADGO(6HPAPAPR)
      STV = 0
      REGIM(9) = 1
      MKR3 = 0
      go to 185
  176 call WRIKOR(M3, 31, 2)
      call ENDKOR
      NUST(1) = 10
      K34 = 10
      FIN = 10
  180 RUSIS = 1
  182 call SPAUD(IG, IV43)
      if (EGO3 .ne. 0) go to 182
      do 185 I = 1, 1400
      EGO2(I) = BL
  185 continue
      NUSTA = 0
      RUSIS = 0
      REGIM(9) = 1
      if (BLO .ne. 4) go to 190
      FOP = 3
  190 if (K34 .ne. 10) go to 30
      return
      end
