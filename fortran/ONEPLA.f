C=======================================================================
C     ONEPLA - Generate *RED cards for the top node box in *HCH.
C
C     Calls READNB to parse node number NUM and child count IN2, reads
C     the top node label card via GETSTR, computes centered box left
C     column O1 and width O2 (min(N1+4, PAGE(2)/3)), and emits a
C     single-column '*SL O1 N2' ruled table containing the centered
C     label and right-aligned node number via WRINUM(0).
C
C     Parameters: none (updates /ONE/, /INS/, /NUM/, /KORT/, /EGO/).
C=======================================================================
      subroutine ONEPLA
      integer PAGE, O1, O2, O3, INS, I1, I2, I3, NUM, IN1, IN2
      integer KORT, IK1, SC1, SC2, SC3, K1, K2, K3, P
      dimension IG(14)
      common /PAGE/ PAGE(6)
      common /ONE/ O1, O2, O3
      common /INS/ INS(24), I1, I2, I3
      common /NUM/ NUM(2), IN1, IN2
      common /KORT/ KORT(14), IK1
      common /SCANER/ SC1, SC2, SC3
      common /KOMA/ K1(2), K2(5), K3
      data P /6H*2/*MD/
      call READNB
      call GETSTR(IG)
      N1 = I3 - I2
      O2 = N1 + 4
      if (PAGE(2) / 3 .lt. N1) O2 = PAGE(2) / 3
      O1 = PAGE(2) / 2 - O2 / 2
      N2 = O1 + O2 - 1
      call ENDKOR
      call WRIKOR(K3, 1, 1)
      call WRIKOR(K2, 1, 2)
      call RASPS(O1, 16, 16, M1, 5, 2)
      IK1 = IK1 + 1
      call WRIKOR(M1, 5, 2)
      call RASPS(N2, 16, 16, M2, 5, 2)
      IK1 = IK1 + 1
      call WRIKOR(M2, 5, 2)
      call ENDKOR
      call WRIKOR(K1, 1, 1)
      call WRIKOR(K3, 2, 1)
      call WRIKOR(P, 1, 6)
      call WRIKOR(INS, I2, N1)
      call ENDKOR
      call WRIKOR(P, 1, 3)
      call WRINUM(0)
      IK1 = IK1 + 1
      call WRIKOR(K3, 3, 1)
      call ENDKOR
      return
      end
