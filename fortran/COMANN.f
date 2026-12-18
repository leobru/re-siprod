C=======================================================================
C     COMANN - Handle *NL/*NR/*NU/*ND cell-border suppression in *SL.
C
C     Called by SPAUD on '*N' followed by a non-space, non-'N' char
C     (SC2): sets border-omit flags in /LRE/:
C       SC2=16 ('R', *NR) -> LRE(6)=1 (suppress right rule)
C       SC2=11 ('D', *ND) -> LRE(4)=1 (suppress bottom rule)
C       SC2=21 ('L', *NL) -> LRE(5)=1 (suppress left rule)
C       SC2=23 ('U', *NU) -> LRE(3)=1 (suppress top rule)
C     Any other character is pushed back (SC1=SC1-1) as plain text.
C
C     Parameters: none (reads/updates /SCANER/; updates /LRE/).
C=======================================================================
      subroutine COMANN
      integer INS, I1, I2, I3, SC1, SC2, SC3, LRE
      common /INS/ INS(24), I1, I2, I3
      common /SCANER/ SC1, SC2, SC3
      common /LRE/ LRE(20)
      if (SC2 .ne. 16) go to 10
      LRE(6) = 1
      go to 99
   10 if (SC2 .ne. 11) go to 20
      LRE(4) = 1
      go to 99
   20 if (SC2 .ne. 21) go to 30
      LRE(5) = 1
      go to 99
   30 if (SC2 .ne. 23) go to 40
      LRE(3) = 1
      go to 99
   40 SC1 = SC1 - 1
   99 return
      end
