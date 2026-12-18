C=======================================================================
C     PILDYK - Write a character at regular byte stride in an array
C              (Lithuanian "pildyk" = fill!).
C
C     Writes byte 6 of ARG_5 into byte positions ARG_2, ARG_2+ARG_4,
C     ..., up to ARG_3 of array ARG_1 (used by WRREM to draw horizontal
C     rules with stride 1 and vertical rules with stride 132).
C
C     Parameters:
C       ARG_1 (in/out) - destination packed 6-char word array.
C       ARG_2 (in)     - 1-based start byte position.
C       ARG_3 (in)     - 1-based end byte position.
C       ARG_4 (in)     - byte stride between writes.
C       ARG_5 (in)     - word containing glyph in byte 6.
C=======================================================================
      subroutine PILDYK(ARG_1, ARG_2, ARG_3, ARG_4, ARG_5)
      integer ARG_1, ARG_2, ARG_3, ARG_4, ARG_5, L_2
      do 10 L_2 = ARG_2, ARG_3, ARG_4
      call RSYMB(ARG_5, 6, ARG_1, L_2)
   10 continue
      return
      end
