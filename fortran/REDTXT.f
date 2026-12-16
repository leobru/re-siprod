      subroutine REDTXT
      integer FIN, REGIM, NUST, RUSIS
      common /FIN/ FIN
      common /REGIM/ REGIM(16)
      common /NUST/ NUST(10)
      common /RUSIS/ RUSIS
      RUSIS = 0
      do 10 I = 1, 25000
      call SPAUD(J, K)
      if (FIN .eq. 1) go to 20
   10 continue
   20 return
      end
