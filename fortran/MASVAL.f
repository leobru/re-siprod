C=======================================================================
C     MASVAL - Fill an integer array with a constant value
C              (Lithuanian "masyvo valymas" = array clearing).
C
C     Sets ARG_1(1..ARG_2) = ARG_3.
C
C     Parameters:
C       ARG_1 (out) - integer array to fill.
C       ARG_2 (in)  - number of words to fill.
C       ARG_3 (in)  - fill value (e.g. 6H      ).
C=======================================================================
      subroutine MASVAL(ARG_1, ARG_2, ARG_3)
      integer ARG_1(1), ARG_2, ARG_3, I
      do 10 I = 1, ARG_2
      ARG_1(I) = ARG_3
   10 continue
      return
      end
