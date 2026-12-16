      subroutine SCAN
      integer INS, I1, I2, I3, SC1, SC2, SC3, ITAB(16)
      common /INS/ INS(24), I1, I2, I3
      common /SCANER/ SC1, SC2, SC3
      data IZ /0/
      data ITAB /
     *  709362340500, 709362340500, 709362340500, 709362340500,
     *  297045545620, 508136411780, 673894223475, 673928860308,
     *  709350507557, 365762887053, 228173373070, 709362340500,
     *  709362340500, 709362340500, 709362340500, 709362340500/
      K = IZ
      call RSYMB(INS, SC1, K, 6)
      SC1 = SC1 + 1
      L = K / 8
      if (L .gt. 15) call KLAIDA(50)
      M = K - L * 8
      N = ITAB(L + 1)
      K2 = 2 ** ((8 - M) * 5)
      SC2 = N / K2
      SC2 = N - SC2 * K2
      SC2 = SC2 / (K2 / 2**5)
      return
      end
