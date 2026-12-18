C=======================================================================
C     IPONUM - Emit the right-aligned 'I P O <num>' header for *IPO.
C
C     If parameters remain on the '*IPO' card (SC1 < I3), calls READNB
C     with NBR=1 to read the diagram number into /NUM/ and writes
C     'I P O <NUM>' positioned at PAGE(2)-IN1-8 via GOTOPO/WRIKOR.
C
C     Parameters: none (reads /INS/, /PAGE/; updates /NUM/, /NBR/,
C                 /SCANER/, /KORT/, /EGO/).
C=======================================================================
      subroutine IPONUM
      integer NUM, IN1, IN2, SC1, SC2, SC3, INS, I1, I2, I3, PAGE, NBR
      integer P
      common /NUM/ NUM(2), IN1, IN2
      common /SCANER/ SC1, SC2, SC3
      common /INS/ INS(24), I1, I2, I3
      common /PAGE/ PAGE(6)
      common /NBR/ NBR
      data P /6HI P O /
      if (SC1 .ge. I3) go to 99
      NBR = 1
      call READNB
      NBR = 0
      N = PAGE(2) - IN1 - 8
      if (N .le. 0) N = 1
      call GOTOPO(N)
      call WRIKOR(P, 1, 6)
      M = 12 - IN1 + 1
      call WRIKOR(NUM, M, IN1)
      call ENDKOR
   99 return
      end
