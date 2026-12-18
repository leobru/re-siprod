C=======================================================================
C     PAPRAP - Main parser and *RED generator for *SUB passports.
C
C     Reads passport cards via GETSTR until '$$' (COMCON(20)),
C     recognizing section prefixes '0='..'10=':
C       0=name: emits 'PODPROGRAMMA <name>' header and '=' underline.
C       1=lang: emits language line and underlines it.
C       2..5, 7..10: emits underlined section heading via RMAKR and
C         copies body lines into EGO2.
C       6=params: flushes buffer via TXTRED(1); lines starting with
C         '=' are formatted into the 5-column parameter table (macros
C         15..17: IMYA / TIP / VXO / VYX / NAZNACHENIE).
C     Flushes accumulated cards in EGO2 through SPAUD when EGO3 >= 95
C     or upon reaching '$$'.
C
C     Parameters: none (updates /EGO/, /INS/, /SCANER/, /RUSIS/).
C     Errors: KLAIDA(300) if section index out of range 1..11.
C=======================================================================
      subroutine PAPRAP
      integer COMCON, COMC2, EGO1, EGO2, EGO3, EGO4
      integer INS, INS1, INS2, INS3, RUSIS, SCAN1, SCAN2, SCAN3
      integer B, EQ, DM, MD, CC, PE, PP
      integer AR0(20), M1(20), M1D(2), M2(10), M2D(3)
      equivalence (M1(1), M1D(1)), (M2(1), M2D(1))
      common /COMCON/ COMCON(20), COMC2
      common /EGO/ EGO1(7200), EGO2(1400), EGO3, EGO4(4800)
      common /INS/ INS(24), INS1, INS2, INS3
      common /RUSIS/ RUSIS
      common /SCANER/ SCAN1, SCAN2, SCAN3
      data B, EQ, DM, MD, CC, PE, PP
     1 /6H      , 6H=     , 6H◇     , 6H*/*MD ,
     2  6HC-C=  , 6H*E    , 6H*P    /
      data M1D /24, 30/
      data M2D /15, 22, 29/
      I24 = 1
      I25 = 1
      I26 = 1
   10 if (EGO3 .ge. 95) go to 200
      call GETSTR(I27)
      I30 = INS2
      I31 = B
      call RNSYMB(INS, INS2, I31, 1, 3)
      if (I31 .eq. COMCON(20)) go to 190
      SCAN1 = INS2
      call SCAN
      if (SCAN2 .eq. 19) go to 20
   15 if (I32 .eq. 7) go to 120
      go to 170
   20 do 25 I33 = 2, 3
      I34 = B
      call RSYMB(I31, I33, I34, 1)
      I35 = I33 + 1
      if (I34 .eq. EQ) go to 30
   25 continue
      go to 15
   30 call RSYMB(B, 1, I31, I35)
      do 35 I33 = 1, 11
      if (I31 .eq. COMCON(I33)) go to 40
   35 continue
      go to 15
   40 I35 = 1
      call SYTINT(I31, I35, I32)
      I32 = I32 + 1
      I36 = 300
      if (I32 .lt. 1) go to 185
      if (I32 .gt. 11) go to 185
      if (I32 .ne. 1) go to 50
      if (I25 .eq. 1) go to 50
      I31 = EGO3 * COMC2 + 1
      EGO2(I31) = PP
      EGO3 = EGO3 + 1
   50 if (I26 .ne. 1) go to 55
      if (I24 .ne. 1) go to 200
      go to 60
   55 I31 = (EGO3 - 1) * COMC2 + 1
      if (I24 .ne. 1 .or. I25 .ne. 1 .and. I32 .eq. 1)
     1 I31 = I31 - COMC2
      call RSYMB(DM, 1, EGO2(I31), I37 + 1)
      if (I24 .ne. 1) go to 200
      I26 = 1
   60 if (I32 .ne. 7) go to 65
      call TXTRED(1)
      call MASVAL(EGO2, 1400, B)
      call RMAKR(I32)
      go to 10
   65 I31 = EGO3 * COMC2 + 1
      call RMAKR(I32)
      I30 = INS2 + I35
      go to (70, 70, 100, 100, 100, 100, 120, 100, 100, 100, 100), I32
   70 call KORNET(I30, I30)
      I37 = INS3 - I30
      call RNSYMB(INS, I30, EGO2(I31), M1(I32), I37)
      if (I32 .eq. 1) go to 80
      I30 = M1(I32) + I37
      call RNSYMB(MD, 1, EGO2(I31), I30, 3)
      I40 = I30 - 4
      call RASPS1(I40, 15, 15, EGO2(I31), I30 + 3, I41)
      I30 = I30 + 3 + I41
      call RNSYMB(CC, 1, EGO2(I31), I30, 2)
      go to 10
   80 I25 = 10
      I31 = EGO3 * COMC2 + 1
      EGO2(I31) = MD
      I40 = M1(I32) + I37 - 10
      I30 = 5
      do 85 I33 = 1, I40
      I30 = I30 + 1
      call RSYMB(CC, 4, EGO2(I31), I30)
   85 continue
      EGO3 = EGO3 + 1
      go to 10
  100 call KORNET(I30, I30)
  105 I37 = INS3 - I30
      I31 = EGO3 * COMC2 + 1
      call RNSYMB(INS, I30, EGO2(I31), 2, I37)
      if (I32 .eq. 7) I37 = I37 + 2
      EGO3 = EGO3 + 1
      go to 10
  120 call KORNET(I30, I30)
      I40 = B
      call RSYMB(INS, I30, I40, 1)
      if (I40 .eq. EQ) go to 130
      if (I26 .eq. 1) go to 105
      go to 170
  130 if (I26 .ne. 1) go to 135
      call RMAKR(17)
      call RMAKR(15)
      I26 = 3
  135 I31 = EGO3 * COMC2 + 1
      call RMAKR(16)
      call KORNET(I30 + 1, I30)
      I40 = 3
      SCAN1 = I30
      do 140 I33 = 1, 6
      call SCAN
      if (SCAN2 .eq. 8) go to 145
      call RSYMB(INS, SCAN1 - 1, EGO2(I31), I40)
      I40 = I40 + 1
  140 continue
  145 I30 = SCAN1
      do 150 I33 = 1, 3
      call KORNET(I30, I30)
      call RSYMB(INS, I30, EGO2(I31), M2(I33))
      I30 = I30 + 1
  150 continue
      go to 100
  170 I31 = EGO3 * COMC2
      if (I32 .eq. 7) I37 = INS3
      I42 = I31 * 6
      do 175 I33 = 1, INS3
      I42 = I42 + 1
      call RSYMB(INS, I33, EGO2, I42)
  175 continue
      EGO3 = EGO3 + 1
      go to 10
  185 call KLAIDA(I36)
      return
  190 I24 = 20
      if (I32 .eq. 7) go to 50
  200 RUSIS = 1
      do 210 I33 = 1, EGO3
      call SPAUD(I43, I43)
  210 continue
      RUSIS = 0
      if (I24 .ne. 1) return
      call MASVAL(EGO2, 1400, B)
      EGO3 = 0
      go to 10
      return
      end
