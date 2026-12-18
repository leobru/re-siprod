C     Confirm BEGPUS raises KLAIDA(101) when TOC sheet capacity is exceeded
C     (2-up: F1 already 4, next BEGPUS makes F1=5 > 4).
      program TOC101
      integer J1, J2, E1, E2, F1, F2, F3, F4, F5, F6, F7, F8
      common /JAU/ J1, J2
      common /EGO/ E1(8601), E2(4800)
      common /FOR/ F1, F2, F3, F4, F5, F6, F7, F8
      J1 = 10
      J2 = 1
      F1 = 4
      F4 = 3
      call BEGPUS
      print 10
   10 format(6HNO ERR)
      stop
      end
