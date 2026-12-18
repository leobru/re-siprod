C=======================================================================
C     KLAIDA - Print a SIPROD error message and halt execution
C              (Lithuanian "klaida" = error).
C
C     Prints 'E R R O R    NR. N' followed by the current 14-word
C     card image in /INS/ and executes STOP.
C
C     Parameters:
C       N (in) - SIPROD error number (10..300; see SIPROD.md).
C=======================================================================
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
