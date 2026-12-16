      subroutine KODKOD
      integer NEW, NEWST, I, J
      common /NEW/ NEW
      common /NEWST/ NEWST(24)
      NEW = 0
      do 20 I = 1, 24
      do 10 J = 1, 6
      call RSYMB(NEWST(I), J, NEW, 6)
      call SCAKOD
      call RSYMB(NEW, 6, NEWST(I), J)
   10 continue
   20 continue
      return
      end
