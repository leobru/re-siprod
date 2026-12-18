C=======================================================================
C     TARNYB - Emit indented structured-pseudocode keywords for *NOT
C              (Lithuanian "tarnybinis zodis" = reserved keyword).
C
C     Handles token classes T1 from WHATYP:
C       1 (DO/WHILE/IF/CASE/PERFORM/BEGIN): increases indent NF1 by 4,
C         checks for 'DO WHILE' pair (sets SAL=10), emits keyword and
C         sets body margins via CSTRIN(NF2, NF3).
C       2 (THEN/ELSE): aligns keyword at NF1 and indents body by +4.
C       3 (END <kw>): aligns 'END <next-token>' at NF1, decreases
C         indent NF1 by 4, and updates margins via CSTRIN.
C
C     Parameters: none (reads /PAGE/, /TYPE/; updates /NOTF/, /SAL/,
C                 /WHO/, /KORT/, /EGO/).
C=======================================================================
      subroutine TARNYB
      integer PAGE, T1, T2, T3, T4, T5, KORT, IK1
      integer NF1, NF2, NF3, W1, W2, SAL, P
      common /PAGE/ PAGE(6)
      common /TYPE/ T1, T2(10), T3, T4, T5
      common /KORT/ KORT(14), IK1
      common /NOTF/ NF1, NF2, NF3
      common /WHO/ W1, W2
      common /SAL/ SAL
      data P /6H*/*G  /
      N1 = PAGE(2)
      call ENDKOR
      call CSTRIN(1, N1)
      go to (10, 40, 50), T1
   10 NF1 = NF1 + 4
      NF2 = NF1 + T5 + 2
      NF3 = PAGE(2) - NF2 + 1
      call ENDKOR
      call WRIKOR(P, 1, 2)
      IK1 = IK1 + 1
      call WRIKOR(P, 1, 2)
      call GOTOPO(NF1)
      if (T3 .ne. 1) go to 20
      M1 = T2(1)
      M2 = T5
      call WHATYP
      if (T4 .eq. 1) go to 15
      NF1 = NF1 - 4
      NF2 = NF2 - 4
      NF3 = NF3 + 4
   15 SAL = 10
      call WRIKOR(M1, 1, M2)
      IK1 = IK1 + 1
      if (T4 .ne. 1) go to 99
      NF2 = NF2 + T5 + 1
      NF3 = PAGE(2) - NF2 + 1
   20 call WRIKOR(T2, 1, T5)
      IK1 = IK1 + 1
   30 call GOTOPO(NF2)
      call ENDKOR
      call CSTRIN(NF2, NF3)
      go to 99
   40 if (NF1 .le. 0) NF1 = 1
      call WRIKOR(P, 1, 3)
      call RASPS(NF1, 16, 16, M3, 5, 2)
      call HOWSMB(M3)
      call WRIKOR(M3, W1, W2)
      call WRIKOR(P, 4, 1)
      call WRIKOR(T2, 1, T5)
      call WRIKOR(P, 1, 2)
      NF2 = NF1 + 4
      NF3 = PAGE(2) - NF2 + 1
      go to 30
   50 if (NF1 .le. 0) NF1 = 1
      call WRIKOR(P, 1, 3)
      call RASPS(NF1, 16, 16, M3, 5, 2)
      call HOWSMB(M3)
      call WRIKOR(M3, W1, W2)
      call WRIKOR(P, 4, 1)
      call WRIKOR(T2, 1, T5)
      IK1 = IK1 + 1
      call WHATYP
      call WRIKOR(T2, 1, T5)
      call WRIKOR(P, 1, 2)
      IK1 = IK1 + 1
      call WRIKOR(P, 1, 2)
      NF1 = NF1 - 4
      NF2 = NF1 + 4
      NF3 = PAGE(2) - NF2 + 1
      if (NF1 .gt. 0) go to 90
      call ENDKOR
      call CSTRIN(1, N1)
      go to 99
   90 go to 30
   99 return
      end
