C=======================================================================
C     TWOPLA - Generate *RED cards for the k child node boxes in *HCH.
C
C     Computes uniform child box width O2 = (PAGE(2)*2/3) / IN2, builds
C     a '*SL' ruled table whose odd columns are the IN2 boxes centered
C     at the x-positions stored in /VER/ (and even columns are blank
C     spacers with '*NU*ND'), reads IN2 label cards via GETSTR, and
C     writes each child's label and number via WRINUM(J).
C
C     Parameters: none (reads /VER/, /PAGE/, /NUM/, /KOMA/; updates
C                 /ONE/, /INS/, /KORT/, /EGO/).
C=======================================================================
      subroutine TWOPLA
      integer VER, IV1, PAGE, O1, O2, O3, KORT, IK1
      integer NUM, IN1, IN2, K1, K2, K3, INS, I1, I2, I3, P1, P2
      dimension IG(14)
      common /VER/ VER(4), IV1
      common /PAGE/ PAGE(6)
      common /ONE/ O1, O2, O3
      common /KORT/ KORT(14), IK1
      common /NUM/ NUM(2), IN1, IN2
      common /KOMA/ K1(2), K2(5), K3
      common /INS/ INS(24), I1, I2, I3
      data P1, P2 /6H*NU*ND, 6H*MD   /
      N1 = -PAGE(2) / 3 + PAGE(2)
      N2 = N1 / IN2
      O2 = N2
      N3 = 0
      call ENDKOR
      call WRIKOR(K3, 1, 1)
      call WRIKOR(K2, 1, 2)
      do 20 I = 1, IN2
      K = 0
      N4 = 2 * I - 1
      call RNSYMB(VER, N4, N3, 5, 2)
      N5 = -N2 / 2 + N3
   10 K = K + 1
      call RASPS(N5, 16, 16, M1, 5, 2)
      call WRIKOR(M1, 5, 2)
      call WRIKOR(K1, 12, 1)
      N5 = N5 + N2 - 1
      if (K .eq. 1) go to 10
   20 continue
      K = 0
   30 K = K + 1
      do 60 J = 1, IN2
      call ENDKOR
      N6 = 2 * J - 1
      call WRIKOR(K1, N6, 1)
      call WRIKOR(K3, 2, 1)
      if (K .ne. 1) go to 40
      call GETSTR(IG)
      N7 = I3 - I2
      call WRIKOR(P2, 1, 3)
      call WRIKOR(INS, I2, N7)
      call ENDKOR
      call WRIKOR(P1, 4, 3)
   40 if (K .eq. 2) call WRINUM(J)
      if (J .eq. IN2) go to 60
      call ENDKOR
      N8 = N6 + 1
      call WRIKOR(K1, N8, 1)
      call WRIKOR(K3, 2, 1)
      call WRIKOR(P1, 1, 6)
   60 continue
      if (K .eq. 1) go to 30
      IK1 = IK1 + 1
      call WRIKOR(K3, 3, 1)
      call ENDKOR
      return
      end
