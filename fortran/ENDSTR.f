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
