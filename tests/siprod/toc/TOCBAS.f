C     Exercise TURINYS in 2-up mode (REGIM(1)=1): BEGTUR/WRITUR/ENDTUR
C     via the personal library, with ENDPUS stubbed empty.
      program TOCBAS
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
      REGIM(I) = 1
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
      ND2 = 1
      STR(1) = 6HONE   
      STR(2) = 6HTWO   
      call WRITUR
      ND2 = 5
      STR(1) = 6HTHREE 
      STR(2) = 6HFOUR  
      call WRITUR
      ND2 = 12
      STR(1) = 6HFIVE  
      STR(2) = 6HSIX   
      call WRITUR
      call ENDTUR
      stop
      end
