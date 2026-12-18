C=======================================================================
C     RMAKR - Append canned 14-word *SUB passport template N to EGO2.
C
C     Copies the N-th 14-word template record from ITAB (containing
C     Russian passport section headings 0..10, parameter-table header/
C     row/layout templates 15..17, and *1M/*2M margin macros 18..19)
C     into E2 at E3*LCON+1 and increments E3. For N >= 17, patches the
C     active PAGE(2) width (and trailing '$' for N=18,19) into the card.
C
C     Parameters:
C       N (in) - template record index (1..19).
C     Side effects: reads /COMCON/, /PAGE/; updates /EGO/.
C=======================================================================
      subroutine RMAKR(N)
      integer C, LCON, E1, E2, E3, E4, PAGE, B
      integer ITAB(300), IT1(266)
      equivalence (ITAB(1), IT1(1))
      common /COMCON/ C(20), LCON
      common /EGO/ E1(7200), E2(1400), E3, E4(4800)
      common /PAGE/ PAGE(6)
      data K10, B /10, 6H◇     /
      data IT1 /6H*2/*1M,6H*MDПOД,6HПPOГPA,6HMMA   ,6H      ,6H      ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H*2/1. ,6HЯЗЫK П,6HPOГPAM,6HИPOBAH,6HИЯ -  ,6H      ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H*2/2. ,6HABTOP,,6H BEPCИ,6HЯ, ДAT,6HA*/*22,6HC-*2/*,
     *6H2M    ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H*2/*1M,6H3. KPA,6HTKOE O,6HПИCAHИ,6HE*/*19,6HC-*2/*,
     *6H2M    ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H*2/*1M,6H4. OБP,6HAЩEHИE,6H*/*12C,6H-*2/*2,6HM     ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H*2/*1M,6H5. OБЩ,6HИE БЛO,6HKИ*/*1,6H4C-*2/,6H*2M   ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H*2/*1M,6H6. OПИ,6HCAHИE ,6HПAPAME,6HTPOB*/,6H*22C-*,
     *6H2/*2M ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H*2/*1M,6H7. ПPИ,6HMEЧAHИ,6HЯ*/*13,6HC-*2/*,6H2M    ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H*2/*1M,6H8. ИCП,6HOЛЬЗYE,6HMЫE ПO,6HДПPOГP,6HAMMЫ*/,
     *6H*27C-*,6H2/*2M ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H*2/*1M,6H9. ДЛИ,6HHA MOД,6HYЛЯ*/*,6H15C-*2,6H/*2M  ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H*2/*1M,6H10. CC,6HЫЛKИ*/,6H*10C-*,6H2/*2M ,6H      ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H1)*3GИ,6HMЯ 2)T,6HИП 3)B,6HXO 4)B,6HЫX 5)*,6HMDHAЗH,
     *6HAЧEHИE,6H 1)*2/,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H1)    ,6H   2)*,6H2G  3),6H*2G  4,6H)*2G  ,6H5)    ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H*ST 1 ,6H6 8 10,6H 12 14,6H 16 18,6H 20   ,6H 56   ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H*1M=*0,6HMCS1  ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H*2M=*0,6HMCS3  ,6H      ,6H      ,6H      ,6H      ,
     *6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,6H      ,
     *6H      /
      N1 = (N - 1) * LCON
      N2 = E3 * LCON
      do 10 I = 1, LCON
      J1 = N2 + I
      J2 = N1 + I
      E2(J1) = ITAB(J2)
   10 continue
      E3 = E3 + 1
      if (N .ge. 17) go to 15
      return
   15 N2 = N2 + 1
      N3 = PAGE(2) - 3
      N4 = 32
      if (N .eq. 17) go to 20
      N4 = 12
      if (N .eq. 18) N3 = PAGE(2)
   20 call RASPS1(N3, K10, K10, E2(N2), N4, N5)
      if (N .eq. 17) return
      N4 = N4 + N5
      call RSYMB(B, 1, E2(N2), N4)
      return
      end
