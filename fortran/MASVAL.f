      subroutine MASVAL(ARG_1, ARG_2, ARG_3)
      integer ARG_1(1), ARG_2, ARG_3, I
      do 10 I = 1, ARG_2
      ARG_1(I) = ARG_3
   10 continue
      return
      end
