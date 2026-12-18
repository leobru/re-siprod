C=======================================================================
C     ENDTUR - Print all accumulated Table of Contents sheets from E4.
C
C     Computes the number of populated sheets from F1 and J2 (2-up vs
C     wide) and prints each sheet (22 words/line) via FORMAT 30 (22A6).
C
C     TOC variant: each sheet starts with a form feed, like ENDPG, and
C     has top + text + bottom lines (F5 + F8; the library version adds
C     F4 again).  Sheet 2 starts 109 lines (2398 words) into E2, as set
C     by BEGPUS.
C
C     Parameters: none (reads /EGO/, /FOR/, /JAU/).
C=======================================================================
      subroutine ENDTUR
      integer E1, E2, F1, F2, J1, J2
      common /EGO/ E1(8601), E2(4800)
      common /FOR/ F1, F2(7)
      common /JAU/ J1, J2
      N = F1
      if (J2 .ne. 1) go to 10
      N = F1 / 2
      M = N * 2
      if (M .ne. F1) N = N + 1
   10 K = (F2(4) + F2(7)) * 22
      I = 1
   20 L1 = 2398 * (I - 1) + 1
      L2 = L1 + K - 1
      print 25
   25 format(1H1)
      print 30, (E2(J), J = L1, L2)
   30 format(22A6)
      I = I + 1
      N = N - 1
      if (N .gt. 0) go to 20
      return
      end
