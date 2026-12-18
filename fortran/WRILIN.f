C=======================================================================
C     WRILIN - Emit vertical stem line below the *HCH top node box.
C
C     Computes top-box center column CEN = O1 + O2/2, estimates top-box
C     height O3 via ONESTR, and emits '*<N3>(*<CEN>GI*/)' to draw N3
C     vertical '|' rows down to the horizontal connector bar.
C
C     Parameters: none (reads /PAGE/, /ONE/, /NUM/, /KOMA/; updates
C                 /CEN/, /WHO/, /KORT/, /EGO/).
C     Errors: KLAIDA(130) if computed stem height N3 <= 0.
C=======================================================================
      subroutine WRILIN
      integer PAGE, CEN, W1, W2, O1, O2, O3, NUM, IN1, IN2
      integer K1, K2, K3, P
      common /PAGE/ PAGE(6)
      common /CEN/ CEN
      common /WHO/ W1, W2
      common /ONE/ O1, O2, O3
      common /NUM/ NUM(2), IN1, IN2
      common /KOMA/ K1(2), K2(5), K3
      data P /6HGI*/) /
      CEN = O2 / 2 + O1
      N1 = PAGE(4) + PAGE(5) + PAGE(6)
      call ONESTR
      N2 = PAGE(4) + O3 + 2
      N3 = N1 / 2 - N2 + 1
      if (N3 .gt. 0) go to 10
      IERR = 130
      go to 20
   10 call WRIKOR(K3, 1, 1)
      call RASPS(N3, 8, 8, M1, 5, 2)
      call HOWSMB(M1)
      call WRIKOR(M1, W1, W2)
      call WRIKOR(K3, 4, 1)
      call WRIKOR(K3, 1, 1)
      call RASPS(CEN, 16, 16, M2, 5, 2)
      call HOWSMB(M2)
      call WRIKOR(M2, W1, W2)
      call WRIKOR(P, 1, 5)
      call ENDKOR
      go to 99
   20 call KLAIDA(IERR)
   99 return
      end
