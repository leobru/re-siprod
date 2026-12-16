      subroutine COMANN
      integer INS, I1, I2, I3, SC1, SC2, SC3, LRE
      common /INS/ INS(24), I1, I2, I3
      common /SCANER/ SC1, SC2, SC3
      common /LRE/ LRE(20)
      if (SC2 .ne. 16) go to 10
      LRE(6) = 1
      go to 99
   10 if (SC2 .ne. 11) go to 20
      LRE(4) = 1
      go to 99
   20 if (SC2 .ne. 21) go to 30
      LRE(5) = 1
      go to 99
   30 if (SC2 .ne. 23) go to 40
      LRE(3) = 1
      go to 99
   40 SC1 = SC1 - 1
   99 return
      end
