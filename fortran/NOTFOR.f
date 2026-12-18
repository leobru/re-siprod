C=======================================================================
C     NOTFOR - Overlay driver for *NOT structured-pseudocode blocks.
C
C     Emits the HIPO header and title via APNOTF, initializes indent
C     state /NOTF/, then reads cards via GETSTR and classifies tokens
C     with WHATYP:
C       - '$' (T1=4): closes a DO/WHILE block when SAL=10, otherwise
C         ends the *NOT block.
C       - Keywords (T1=1..3): delegated to TARNYB for indentation and
C         margin updates.
C       - CASE labels 'n.' (T1=5) and plain text (T1=0): emitted with
C         appropriate *0MCS margins via CSTRIN and WRIKOR.
C
C     Parameters: none (updates /INS/, /SCANER/, /NOTF/, /TYPE/,
C                 /KORT/, /SAL/, /EGO/).
C=======================================================================
      subroutine NOTFOR
      integer INS, I1, I2, I3, PAGE, NF1, NF2, NF3
      integer SC1, SC2, SC3, T1, T2, T3, T4, T5, KORT, IK1, SAL, P
      dimension IG(14)
      common /INS/ INS(24), I1, I2, I3
      common /PAGE/ PAGE(6)
      common /NOTF/ NF1, NF2, NF3
      common /SCANER/ SC1, SC2, SC3
      common /TYPE/ T1, T2(10), T3, T4, T5
      common /KORT/ KORT(14), IK1
      common /SAL/ SAL
      data P /6H*/    /
      call APNOTF
      NF1 = -3
      NF2 = NF1 + 10
      NF3 = PAGE(2) - 11
   10 call ENDKOR
      call GETSTR(IG)
      SC1 = I2
   15 if (SC1 .ge. I3) go to 10
      call WHATYP
      if (T1 .ne. 4) go to 20
      if (SAL .ne. 10) go to 90
      SAL = 0
      NF2 = NF1 + 4
      NF3 = PAGE(2) - NF2 + 1
      call ENDKOR
      call CSTRIN(NF2, NF3)
      call WRIKOR(P, 1, 2)
      go to 15
   20 if (T1 .eq. 0 .or. T1 .eq. 5) go to 30
      call TARNYB
      go to 15
   30 N1 = T5 + 1
      if (T1 .eq. 0) go to 40
      NF2 = NF1 + 4
      NF3 = PAGE(2) - NF2 + 1
      call CSTRIN(NF2, NF3)
      call WRIKOR(P, 1, 2)
      IK1 = IK1 + 1
      call WRIKOR(P, 1, 2)
      call ENDKOR
   40 call WRIKOR(T2, 1, N1)
      if (T1 .eq. 0) go to 15
      NF2 = NF2 + 4
      NF3 = PAGE(2) - NF2 + 1
      call GOTOPO(5)
      call CSTRIN(NF2, NF3)
      go to 15
   90 call ENDKOR
      return
      end
