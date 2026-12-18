C=======================================================================
C     WRITEH - Overlay driver for *HCH hierarchy-chart diagrams.
C
C     Emits '*P' if this is not the first block (GOT.ne.1), then builds
C     the *RED card sequence for a 1-to-k hierarchy diagram:
C       ONEPLA (top node box), WRILIN (vertical stem down from top),
C       WRIHOR (horizontal bar across children), WRIVER (vertical
C       connectors to each child), TWOPLA (row of k child node boxes).
C
C     Parameters: none (reads /GOT/; generates *RED cards in /EGO/).
C=======================================================================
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
