      subroutine TAMPYK
      integer REGIM, SC1, SC2, SC3, STR, IS1, IS2, IS3, INS, I1, I2
      integer BEN, IB, DDR, B
      common /REGIM/ REGIM(16)
      common /SCANER/ SC1, SC2, SC3
      common /STR/ STR(24), IS1, IS2, IS3
      common /INS/ INS(24), I1, I2(2)
      common /BEN/ BEN(14), IB
      common /DDR/ DDR
      data B /6H      /
      IB = 0
      M = B
      N = SC1
      SC1 = DDR
      call SCAN
      SC1 = N
      if (SC2 .eq. 8) IB = B
      call RSYMB(STR, IS3, M, 6)
      if (M .ne. B .and. IB .eq. B) go to 99
      call TARPOZ
      if (BEN(3) .eq. 0) go to 99
      call TAMTXT
   99 return
      end
