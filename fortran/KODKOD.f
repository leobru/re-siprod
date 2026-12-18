C=======================================================================
C     KODKOD - Recode all 144 characters of /NEWST/ via SCAKOD.
C
C     Iterates over all 24 words (6 bytes each) of NEWST, passing each
C     character through SCAKOD via /NEW/ and writing the translated
C     byte back in place.
C
C     Parameters: none (updates /NEWST/, /NEW/).
C=======================================================================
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
