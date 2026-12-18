C=======================================================================
C     NEWSTR - Start a new indented paragraph (*nS).
C
C     Flushes the current line if non-empty (IS1.ne.IS2) via ENDSTR
C     (and BEGSTR if on the same page), then sets the 3-space paragraph
C     indent IS1 = IS2 + 3.
C
C     Parameters: none (updates /STR/, /NDAB/).
C=======================================================================
      subroutine NEWSTR
      integer STR, IS1, IS2, IS3, ND1, ND2, ND3, M
      common /STR/ STR(24), IS1, IS2, IS3
      common /NDAB/ ND1, ND2, ND3(2)
      if (IS1 .eq. IS2) go to 10
      M = ND2
      call ENDSTR
      if (ND2 .eq. M) call BEGSTR
   10 IS1 = IS2 + 3
      return
      end
