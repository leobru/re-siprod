C=======================================================================
C     WRIIPO - Overlay driver for *IPO (HIPO diagram) blocks.
C
C     Emits '*P' if GOT.ne.1, writes the 'I P O <n>' header via IPONUM
C     and the 3-column INPUT / PROCESS / OUTPUT '*ST' table setup via
C     RASKOM, then copies input cards into /KORT/ (inserting '*2/'
C     before each 'k)' cell tag, k <= 3) until '$' ends the block.
C
C     Parameters: none (reads /GOT/; updates /INS/, /SCANER/, /KORT/,
C                 /EGO/).
C     Errors: KLAIDA(200) if a cell tag 'k)' has k > 3.
C=======================================================================
      subroutine WRIIPO
      integer INS, I1, I2, I3, SC1, SC2, SC3, GOT, P
      dimension IG(14)
      common /INS/ INS(24), I1, I2, I3
      common /SCANER/ SC1, SC2, SC3
      common /GOT/ GOT
      data P /6H*P◇*2//
      if (GOT .eq. 1) go to 5
      call WRIKOR(P, 1, 2)
      call ENDKOR
    5 call IPONUM
      call RASKOM
      call GETSTR(IG)
      SC1 = I2
      call WRIKOR(P, 4, 3)
   10 N1 = SC1
   15 if (SC1 .ge. I3) go to 40
      call SCAN
      if (SC2 .eq. 22) go to 50
      if (SC2 .ne. 19) go to 15
      N2 = SC1 - 1
      N3 = SC1 - 2
      call SYTINT(INS, N2, N4)
      SC1 = N2
      call SCAN
      if (SC2 .ne. 25) go to 15
      if (N4 .le. 3) go to 20
      IERR = 200
      go to 60
   20 N5 = N3 - N1 + 1
      call WRIKOR(INS, N1, N5)
      call WRIKOR(P, 4, 3)
      N2 = N3 + 1
      call WRIKOR(INS, N2, 2)
      go to 10
   40 N5 = I3 - N1
      call WRIKOR(INS, N1, N5)
      call GETSTR(IG)
      call ENDKOR
      SC1 = I2
      go to 10
   50 N5 = SC1 - N1
      call WRIKOR(INS, N1, N5)
      call ENDKOR
      go to 99
   60 call KLAIDA(IERR)
   99 return
      end
