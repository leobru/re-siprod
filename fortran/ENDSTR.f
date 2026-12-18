C=======================================================================
C     ENDSTR - Emit the current line and advance page if past bottom.
C
C     If NDAB(1) + REGIM(2) - 1 has reached or exceeded the text height
C     PAGE(4)+PAGE(5), calls ENDPG and BEGPG; otherwise writes the line
C     with TOPAGE.
C
C     Parameters: none (reads /NDAB/, /PAGE/, /REGIM/; calls TOPAGE or
C                 ENDPG+BEGPG).
C=======================================================================
      subroutine ENDSTR
      integer NDAB, PAGE, REGIM
      common /NDAB/ NDAB(4)
      common /PAGE/ PAGE(6)
      common /REGIM/ REGIM(16)
      if (NDAB(1) - PAGE(4) - PAGE(5) + REGIM(2) .lt. 1) go to 10
      call ENDPG
      call BEGPG
      go to 20
   10 call TOPAGE
   20 return
      end
