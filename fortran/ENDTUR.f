C=======================================================================
C     ENDTUR - Print all accumulated Table of Contents sheets from E4.
C
C     Computes the number of populated 2400-word sheets from F1 and
C     J2 (2-up vs wide) and prints each sheet (22 words/line) via
C     FORMAT 30 (22A6).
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
   10 K = (F2(3) + F2(4) + F2(7)) * 22
      I = 1
   20 L1 = 2400 * (I - 1) + 1
      L2 = L1 + K - 1
      print 30, (E2(J), J = L1, L2)
   30 format(22A6)
      I = I + 1
      N = N - 1
      if (N .eq. 1) go to 20
      return
      end
