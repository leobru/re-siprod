C=======================================================================
C     STANDA - Activate ESKD Format A page geometry (84 x 70).
C
C     If called mid-document (ARPI.ne.10), flushes the current sheet
C     (emitting a blank right half if on an odd 2-up page) before
C     switching. Loads Format A geometry (84, 70, 11, 67, 6, 6, 60, 4)
C     into /PAGE/, /LOL/, and /FORMA/, sets REGIM(1)=10, NUST(1)=10,
C     ST1=10, and starts the new page via BEGPG when ARPI.ne.10.
C
C     Parameters: none (updates /STAND/, /FORMA/, /PAGE/, /REGIM/,
C                 /LOL/, /NUST/).
C=======================================================================
      subroutine STANDA
      integer ST1, ST2, ST3, FORMA, PAGE, REGIM, LOL, NUST
      integer ND1, ND2, ND3, ARPI, ITAB(8)
      common /STAND/ ST1, ST2, ST3(4)
      common /FORMA/ FORMA(16)
      common /PAGE/ PAGE(6)
      common /REGIM/ REGIM(16)
      common /LOL/ LOL(16)
      common /NUST/ NUST(10)
      common /NDAB/ ND1, ND2, ND3(2)
      common /ARPI/ ARPI
      data ITAB /84, 70, 11, 67, 6, 6, 60, 4/
      if (ARPI .eq. 10) go to 10
      M1 = ST2
      ST2 = 0
      M2 = ND2 / 2
      if (M2 * 2 .eq. ND2 .or. REGIM(1) .eq. 10) go to 5
      call ENDPG
      call BEGPG
    5 call ENDPG
      ST2 = M1
   10 do 20 I = 1, 6
   20 PAGE(I) = ITAB(I + 2)
      do 30 I = 1, 8
      LOL(I) = ITAB(I)
      FORMA(I) = ITAB(I)
      LOL(I + 8) = ITAB(I)
      FORMA(I + 8) = ITAB(I)
   30 continue
      REGIM(1) = 10
      NUST(1) = 10
      ST1 = 10
      if (ARPI .ne. 10) call BEGPG
      return
      end
