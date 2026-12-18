C=======================================================================
C     RASKOM - Emit the 3-column INPUT/PROCESS/OUTPUT table header
C              for *IPO diagrams.
C
C     Divides PAGE(2) into three equal columns of width N1=PAGE(2)/4
C     separated by gutters N2, emits '*ST c1 c2 c3 c4 c5 c6', and
C     writes letter-spaced (*RC) centered column titles 'INPUT',
C     'PROCESS', 'OUTPUT' in cells 1), 2), 3), followed by '*0RC*2/'.
C
C     Parameters: none (reads /PAGE/; updates /WHO/, /KORT/, /EGO/).
C=======================================================================
      subroutine RASKOM
      integer PAGE, W1, W2, P1, P2, P3, P4, ITAB(3)
      common /PAGE/ PAGE(6)
      common /WHO/ W1, W2
      data P1, P2, P3, P4 /6H*ST   , 6H*RCG  , 6H*0RC2/, 6H1)2)3)/
      data ITAB /6HINPUTP, 6HROCESS, 6HOUTPUT/
      call WRIKOR(P3, 1, 1)
      call WRIKOR(P3, 5, 2)
      N1 = PAGE(2) / 4
      N2 = PAGE(2) - N1 * 3
      N2 = N2 / 4
      call WRIKOR(P1, 1, 3)
      N3 = 1
      do 10 I = 1, 6
      N4 = N2
      N5 = I / 2
      if (N5 * 2 .eq. I) N4 = N1
      N3 = N3 + N4
      call RASPS(N3, 16, 16, M1, 5, 2)
      call WRIKOR(M1, 5, 2)
      call WRIKOR(P1, 6, 1)
   10 continue
      call ENDKOR
      N6 = 1
      N1 = 5
      N7 = 1
      N8 = N4 / 2 - 6
      if (N8 .le. 0) N8 = 1
      call RASPS(N8, 16, 16, M2, 5, 2)
      call HOWSMB(M2)
      do 30 J = 1, 3
      call WRIKOR(P4, N7, 2)
      if (J .eq. 1) call WRIKOR(P2, 1, 3)
      call WRIKOR(P2, 1, 1)
      call WRIKOR(M2, W1, W2)
      call WRIKOR(P2, 4, 1)
      call WRIKOR(ITAB, N6, N1)
      call WRIKOR(P2, 6, 1)
      N7 = N7 + 2
      N6 = N6 + N1
      N1 = 7
      if (J .eq. 2) N1 = 6
   30 continue
      call WRIKOR(P3, 1, 4)
      call WRIKOR(P3, 1, 1)
      call WRIKOR(P3, 5, 2)
      call ENDKOR
      return
      end
