C=======================================================================
C     SCAN - Classify the next character in /INS/ and advance cursor.
C
C     Extracts byte SC1 from INS, increments SC1, and looks up its
C     5-bit character class in the packed 16-word table ITAB (8 entries
C     per word, 5 bits each), storing the class in SC2:
C       1=F 2=T 3=S 4=/ 5=G 6=P 7=* 8=space 9=C 10=H 11=D 12=N 13=O
C       14=W/( 15=M 16=R 17=E 18=K 19=digit 20=other 21=L 22=$ 23=U
C       24=A 25=).
C
C     Parameters: none (reads /INS/; updates /SCANER/).
C     Errors: KLAIDA(50) if character code >= 128.
C=======================================================================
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
