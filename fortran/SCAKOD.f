C=======================================================================
C     SCAKOD - Translate one character code using table /IMA/.
C
C     Looks up character code NEW (0..143) in code-page row REG of
C     IMA(5,36), where each word packs four 10-bit target codes, and
C     replaces NEW with the translated value.
C
C     Parameters: none (reads /REG/, /IMA/; updates /NEW/).
C=======================================================================
      subroutine SCAKOD
      integer NEW, REG, IMA
      common /NEW/ NEW
      common /REG/ REG
      common /IMA/ IMA(5, 36)
      K1 = NEW / 8
      K2 = NEW - K1 * 8
      K3 = 2 * K1 + 1
      if (K2 .le. 3) go to 10
      K3 = K3 + 1
      K2 = K2 - 4
   10 K4 = IMA(REG, K3)
      K5 = 2 ** (10 * (4 - K2))
      NEW = K4 / K5
      NEW = K4 - NEW * K5
      NEW = NEW / (K5 / 1024)
      return
      end
