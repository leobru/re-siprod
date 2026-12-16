      subroutine PILDYK(ARG_1, ARG_2, ARG_3, ARG_4, ARG_5)
      integer ARG_1, ARG_2, ARG_3, ARG_4, ARG_5, L_2
      do 10 L_2 = ARG_2, ARG_3, ARG_4
      call RSYMB(ARG_5, 6, ARG_1, L_2)
   10 continue
      return
      end
