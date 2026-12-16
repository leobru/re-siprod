      subroutine KLAIDA(N)
      integer INS, I1, I2, I3, N, I
      common /INS/ INS(24), I1, I2, I3
      print 10, N
   10 format(//,19X,'E R R O R    NR.',I7)
      print 20, (INS(I), I = 1, 14)
   20 format(/,19X,'O Б P A З  П E P Ф O K A P T Ы :',//,2X,14A6)
      stop
      return
      end
