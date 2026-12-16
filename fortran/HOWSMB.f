      subroutine HOWSMB(A)
      integer A, W1, W2, T, B
      common /WHO/ W1, W2
      data B /6H      /
      T = B
      call RSYMB(A, 5, T, 6)
      W2 = 2
      if (T .eq. B) W2 = 1
      W1 = 7 - W2
      return
      end
