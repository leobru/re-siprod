      subroutine WRITEH
      integer GOT, P
      common /NUNU/ NUNU
      common /NUST/ NUST(10)
      common /GOT/ GOT
      common /REGIM/ REGIM(16)
      data P /6H*P    /
      if (GOT .eq. 1) go to 10
      call WRIKOR(P, 1, 2)
   10 call ONEPLA
      call WRILIN
      call WRIHOR
      call WRIVER
      call TWOPLA
      return
      end
