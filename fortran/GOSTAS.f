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
