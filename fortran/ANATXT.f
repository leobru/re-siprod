C=======================================================================
C     ANATXT - Scan /INS/ for the next table-cell segment, 'k)', or '$'.
C
C     Scans from SC1 to I3 in /INS/ to find the extent T2..T3 of text
C     for the active table cell, stopping at:
C       - 'k)' (digits followed by ')'): sets T1=k, updates /ATV/
C         column-used bitmask via RWINF, and trims trailing blanks.
C       - '$' (SC2=22): sets T4=1 (end of table) and trims blanks.
C       - end of card (I3): sets T3=SC1-1 (cell continues on next card).
C
C     Parameters: none (reads /INS/; updates /TXT/, /SCANER/, /ATV/,
C                 /INF/).
C=======================================================================
      subroutine ANATXT
      integer INS, I1, I2, I3, STR, IS1, IS2, IS3
      integer T1, T2, T3, T4, SC1, SC2, SC3, LRE
      integer ATV1, ATV2, INF1, INF2, INF3
      common /INS/ INS(24), I1, I2, I3
      common /STR/ STR(24), IS1, IS2, IS3
      common /TXT/ T1, T2, T3, T4
      common /SCANER/ SC1, SC2, SC3
      common /LRE/ LRE(20)
      common /ATV/ ATV1, ATV2
      common /INF/ INF1, INF2, INF3
      T2 = 0
      T1 = 0
      T4 = 0
      K = 0
   10 call SCAN
      if (SC2 .ne. 19) go to 30
      N1 = SC1 - 1
      N2 = N1
      call SYTINT(INS, N2, N3)
      SC1 = N2
      call SCAN
      if (SC2 .eq. 25) go to 20
      if (T2 .eq. 0) T2 = N1
      K = 0
      SC1 = SC1 - 1
      go to 50
   20 T1 = N3
      T3 = N1 - K - 1
      INF1 = ATV1
      INF2 = T1
      call RWINF
      ATV1 = INF1
      ATV2 = INF3
      go to 70
   30 if (SC2 .ne. 22) go to 40
      T3 = SC1 - K - 2
      T4 = 1
      go to 70
   40 if (SC2 .eq. 8) go to 45
      K = 0
      if (T2 .ne. 0) go to 50
      T2 = SC1 - 1
      go to 50
   45 K = K + 1
   50 if (SC1 .ge. I3) go to 60
      go to 10
   60 T3 = SC1 - 1
   70 if (T2 .eq. 0) T3 = 0
      return
      end
