C=======================================================================
C     PAPAPR - Overlay entry point for *SUB subroutine-passport blocks
C              (Lithuanian "paprogrames aprasymas").
C
C     Initializes /COMCON/ via DATA ('0='..'11=', '$$', LCON=14),
C     clears the remaining portion of EGO2 to blanks, emits macros 18
C     and 19 (*1M and *2M margin macros) via RMAKR, and invokes PAPRAP.
C
C     Parameters: none (updates /COMCON/, /EGO/).
C=======================================================================
      subroutine PAPAPR
      integer C1, C1B, C1C, C2, E1, E2, E3, E4, INS, I1, I2, I3, NUST
      integer RUSIS, B, N, I
      common /COMCON/ C1(12), C1B(7), C1C, C2
      common /EGO/ E1(7200), E2(1400), E3, E4(4800)
      common /INS/ INS(24), I1, I2, I3
      common /NUST/ NUST(10)
      common /RUSIS/ RUSIS
      data B /6H      /
      data C1
     * /6H0=    ,6H1=    ,6H2=    ,6H3=    ,6H4=    ,6H5=    ,
     *  6H6=    ,6H7=    ,6H8=    ,6H9=    ,6H10=   ,6H11=   /
      data C1C /6H◇◇    /
      data C2 /14/
      N = E3 * C2 + 1
      do 10 I = N, 1400
      E2(I) = B
   10 continue
      call RMAKR(18)
      call RMAKR(19)
      call PAPRAP
      return
      end
