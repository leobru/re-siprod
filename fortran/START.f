C=======================================================================
C     START - Initialize global card-staging and diagram-syntax tables.
C
C     Clears the 14-word card staging buffer /KORT/ to blanks, resets
C     IK=1, clears EGO3 (queued card count) and FOP, sets NUNU=1, and
C     populates /KOMA/ with constant command characters via DATA.
C
C     Parameters: none (communicates via /KORT/, /EGO/, /FOP/, /KOMA/,
C                 /NUNU/).
C=======================================================================
      subroutine START
      integer KORT, IK, E1, E2, E3, E4, FOP, K1, K2, K3, NUNU, B, I
      common /KORT/ KORT(14), IK
      common /EGO/ E1(7200), E2(1400), E3, E4(4800)
      common /FOP/ FOP
      common /KOMA/ K1(2), K2(5), K3
      common /NUNU/ NUNU
      data B /6H      /
      data K1 /6H123456, 6H7890  /
      data K3 /6H*)◇(I-/
      data K2(1) /6HSLFGC//
      FOP = 0
      do 10 I = 1, 14
      KORT(I) = B
   10 continue
      IK = 1
      E3 = 0
      NUNU = 1
      return
      end
