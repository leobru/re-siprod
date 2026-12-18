C=======================================================================
C     NAMENF - Read and emit the centered title card for a *NOT block.
C
C     Narrows margins to (5, PAGE(2)-10) via CSTRIN, reads the title
C     card via GETSTR, emits '*2/*T<title>', restores full width
C     (1, PAGE(2)), and appends '*2/'.
C
C     Parameters: none (reads /PAGE/; updates /INS/, /KORT/, /EGO/).
C=======================================================================
      subroutine NAMENF
      integer INS, I1, I2, I3, SC1, SC2, SC3, PAGE, W1, W2, P, M4(14)
      common /INS/ INS(24), I1, I2, I3
      common /SCANER/ SC1, SC2, SC3
      common /PAGE/ PAGE(6)
      common /WHO/ W1, W2
      data P /6H*2/*T /
      K = 0
      M1 = 5
      M2 = PAGE(2) - 10
      if (M2 .le. 10) go to 20
   10 call CSTRIN(M1, M2)
   20 call WRIKOR(P, 1, 3)
      if (K .eq. 1) go to 99
      call GETSTR(M4)
      M3 = I3 - I2
      call WRIKOR(P, 4, 2)
      call WRIKOR(INS, I2, M3)
      call ENDKOR
      M1 = 1
      M2 = PAGE(2)
      K = 1
      go to 10
   99 return
      end
