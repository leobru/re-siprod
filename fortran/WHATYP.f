C=======================================================================
C     WHATYP - Extract and classify the next token in a *NOT card.
C
C     Reads the next space-delimited word from /INS/ into T2(1..10)
C     (length T5) and classifies it into T1:
C       0 = ordinary text
C       1 = block opener: DO (T3=1), WHILE (T4=1), IF, CASE (SAL=20),
C           PERFORM, BEGIN
C       2 = clause keyword: THEN, ELSE
C       3 = block closer: END
C       4 = '$' terminator
C       5 = numeric CASE label '<digits>.' (recognized when SAL=20).
C     Resets SAL=0 on T1=1 or T1=3.
C
C     Parameters: none (reads /INS/; updates /SCANER/, /TYPE/, /SAL/).
C=======================================================================
      subroutine WHATYP
      integer INS, I1, I2, I3, SC1, SC2, SC3
      integer T1, T2, T3, T4, T5, SAL, B, DOT
      integer ITAB(8), IPOS(11), MW(2)
      equivalence (ITAB(8), IPOS(1))
      common /INS/ INS(24), I1, I2, I3
      common /SCANER/ SC1, SC2, SC3
      common /TYPE/ T1, T2(10), T3, T4, T5
      common /SAL/ SAL
      data B, DOT /6H      , 6H.     /
      data ITAB /6HDOWHIL,6HEIFCAS,6HEPERFO,6HRMBEGI,
     * 6HNTHENE,6HLSEEND,6H◇     ,6H      /
      data IPOS /1,3,8,10,14,21,26,30,34,37,38/
      T3 = 0
      T4 = 0
      T5 = 0
      T1 = 0
   10 if (SC1 .ge. I3) go to 90
      call SCAN
      if (SC2 .eq. 8) go to 10
      N1 = SC1 - 1
      T5 = 0
   15 T5 = T5 + 1
      if (SC1 .ge. I3) go to 20
      call SCAN
      if (SC2 .ne. 8) go to 15
   20 do 25 I = 1, 10
      T2(I) = B
   25 continue
      call RNSYMB(INS, N1, T2, 1, T5)
      N2 = SC1
      if (SAL .ne. 20) go to 40
      M = B
      call RSYMB(INS, SC1 - 2, M, 1)
      if (M .ne. DOT) go to 40
      do 35 J = 2, T5
      SC1 = N2 - J - 1
      call SCAN
      if (SC2 .ne. 19) go to 40
   35 continue
      SC1 = N2
      T1 = 5
      go to 90
   40 SC1 = N2
      K = 0
   45 MW(1) = B
      MW(2) = B
      K = K + 1
      N1 = IPOS(K)
      N3 = IPOS(K + 1) - N1
      call RNSYMB(ITAB, N1, MW, 1, N3)
      if (T2(1) .eq. MW(1) .and. T2(2) .eq. MW(2)) go to 50
      if (K .lt. 10) go to 45
      go to 90
   50 T1 = 2
      if (K .eq. 1) T3 = 1
      if (K .eq. 2) T4 = 1
      if (K .le. 6) T1 = 1
      if (K .eq. 9) T1 = 3
      if (K .eq. 10) T1 = 4
      if (K .eq. 4) SAL = 20
   90 if (T1 .eq. 1 .or. T1 .eq. 3) SAL = 0
      return
      end
