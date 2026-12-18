C=======================================================================
C     GOSTAS - Load standard GOST 2-up page geometry into /LOL/.
C
C     Copies the 8-word default geometry (width=64, height=66,
C     margins: left=5, text=56, right=3, top=3, lines=60, bottom=3)
C     into both halves LOL(1..8) and LOL(9..16) for NUSTA.
C
C     Parameters: none (updates /LOL/).
C=======================================================================
      subroutine GOSTAS
      integer LOL, I, M(8)
      common /LOL/ LOL(16)
      data M /64, 66, 5, 56, 3, 3, 60, 3/
      do 10 I = 1, 8
      LOL(I) = M(I)
      LOL(I + 8) = M(I)
   10 continue
      return
      end
