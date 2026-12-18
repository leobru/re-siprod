C=======================================================================
C     TXTRED - Flush the internal generated card queue through SPAUD.
C
C     Sets copy count RPT=min(N,10) and RUSIS=1 (read from EGO2), then
C     calls SPAUD until EGO3 reaches 0, and restores RUSIS=0.
C
C     Parameters:
C       N (in) - requested sheet repetition count (clamped to <= 10).
C     Side effects: updates /RPT/, /RUSIS/; drains /EGO/ queue.
C=======================================================================
      subroutine TXTRED(N)
      integer RPT, EGO1, EGO2, EGO3, EGO4, RUSIS, N, I, J
      common /RPT/ RPT
      common /EGO/ EGO1(7200), EGO2(1400), EGO3, EGO4(4800)
      common /RUSIS/ RUSIS
      RPT = N
      if (RPT .gt. 10) RPT = 10
      RUSIS = 1
   10 call SPAUD(I, J)
      if (EGO3 .gt. 0) go to 10
      RUSIS = 0
      return
      end
