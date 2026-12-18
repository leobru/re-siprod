C=======================================================================
C     APNOTF - Emit *NOT page header ('HIPO <id>' and right-side tag).
C
C     Reads up to two tokens remaining on the '*NOT' directive card via
C     WHATYP: writes '*P' (if GOT.ne.1) + '*4GHIPO <tok1>', and if a
C     second token is present, right-aligns 'P<tok2>' near PAGE(2).
C     Then calls NAMENF to format the centered block title card.
C
C     Parameters: none (reads /PAGE/, /GOT/; updates /INS/, /SCANER/,
C                 /TYPE/, /WHO/, /KORT/, /EGO/).
C=======================================================================
      subroutine APNOTF
      integer PAGE, INS, I1, I2, I3, SC1, SC2, SC3
      integer T1, T2, T3, T4, W1, W2, GOT, P1, P2
      dimension M(3)
      common /PAGE/ PAGE(6)
      common /INS/ INS(24), I1, I2, I3
      common /SCANER/ SC1, SC2, SC3
      common /TYPE/ T1, T2(10), T3(2), T4
      common /WHO/ W1, W2
      common /GOT/ GOT
      data P1, P2 /6HHIPO *, 6H    4G/
      K = 0
   10 if (SC1 .ge. I3) go to 30
      call WHATYP
      K = K + 1
      call WRIKOR(P1, 6, 1)
      if (K .eq. 2) go to 20
      if (GOT .eq. 1) go to 15
      call WRIKOR(P1, 3, 1)
      call WRIKOR(P1, 6, 1)
   15 call WRIKOR(P2, 5, 2)
      call WRIKOR(P1, 1, 5)
      call WRIKOR(T2, 1, T4)
      go to 10
   20 N = PAGE(2) - T4 - 4
      call RASPS(N, 16, 16, M(1), 5, 2)
      call HOWSMB(M(1))
      call WRIKOR(M(1), W1, W2)
      call WRIKOR(P2, 6, 1)
      call WRIKOR(P1, 3, 1)
      call WRIKOR(T2, 1, T4)
   30 call ENDKOR
      call NAMENF
      return
      end
