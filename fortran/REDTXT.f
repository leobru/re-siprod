C=======================================================================
C     REDTXT - Run the *RED formatted-text loop over punched cards.
C
C     Sets RUSIS=0 (card input) and invokes SPAUD up to 25000 times
C     until SPAUD sets FIN=1 on encountering '*E'.
C
C     Parameters: none (updates /RUSIS/, reads /FIN/).
C=======================================================================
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
