C     Exercise TURINYS in wide mode (REGIM(1)=10): no +64 column shift,
C     BEGPUS sheet cap is 2 instead of 4.
      program TOCWID
      integer J1, J2, E1, E2, F1, F2, F3, F4, F5, F6, F7, F8
      integer STR, IS1, IS2, IS3, PAGE, REGIM, ND1, ND2, ND3, I
      common /JAU/ J1, J2
      common /EGO/ E1(8601), E2(4800)
      common /FOR/ F1, F2, F3, F4, F5, F6, F7, F8
      common /STR/ STR(24), IS1, IS2, IS3
      common /PAGE/ PAGE(6)
      common /REGIM/ REGIM(16)
      common /NDAB/ ND1, ND2, ND3(2)
      do 1 I = 1, 16
      REGIM(I) = 10
      PAGE(I) = 0
    1 continue
      PAGE(4) = 3
      PAGE(5) = 20
      PAGE(6) = 3
      IS1 = 1
      IS2 = 1
      IS3 = 40
      J1 = 0
      do 2 I = 1, 24
      STR(I) = 6H      
    2 continue
      ND2 = 2
      STR(1) = 6HWIDE  
      STR(2) = 6HHEAD  
      call WRITUR
      ND2 = 9
      STR(1) = 6HANOTHE
      STR(2) = 6HR     
      call WRITUR
      call ENDTUR
      stop
      end
