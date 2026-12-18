C=======================================================================
C     ENDKOR - Flush staged 14-word card /KORT/ into queue EGO2.
C
C     If KORT is non-empty (IK.ne.1), verifies queued count E3 < 100,
C     copies KORT(1..14) to E2(E3*14+1..E3*14+14), resets KORT to
C     blanks and IK=1, and increments E3.
C
C     Parameters: none (updates /KORT/, /EGO/).
C     Errors: KLAIDA(101) if generated card queue exceeds 100 cards.
C=======================================================================
      subroutine ENDKOR
      integer E1, E2, E3, E4, KORT, IK, B
      common /EGO/ E1(7200), E2(1400), E3, E4(4800)
      common /KORT/ KORT(14), IK
      data B /6H      /
      if (IK .eq. 1) go to 99
      if (E3 .ge. 100) call KLAIDA(101)
      N = E3 * 14
      do 10 I = 1, 14
      E2(N + I) = KORT(I)
      KORT(I) = B
   10 continue
      IK = 1
      E3 = E3 + 1
   99 return
      end
