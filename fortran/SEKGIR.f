C=======================================================================
C     SEKGIR - Draw or suppress *SL ruled-table cell borders
C              (Lithuanian "sekcijos gaires" = cell guides/rules).
C
C     Operates in two modes controlled by SL1:
C       - Per-cell mode (SL1.ne.10): marks borders suppressed by
C         *NU/*ND/*NL/*NR (/LRE/) in bitmasks SUT1 (horiz) / SUT2
C         (vert) so they are skipped during row finalization.
C       - Row-final mode (SL1=10): iterates over all columns T1=1..NRD2
C         and all 4 sides S1=1..4 (top, bottom, left, right), skipping
C         already-drawn or suppressed sides in SUT1/SUT2, computing
C         coordinates via KOKSEK/ADRSEK/KOKSON, and drawing segments
C         across 1..3 sheets (via SEKDYD) using WRREM. Clears SUT1/SUT2.
C
C     Parameters: none (updates /SUT/, /INF/, /ADR/, /SEP/, /LYG/,
C                 /DYD/, /TAB/, /EGO/).
C=======================================================================
      subroutine SEKGIR
      integer SEK, LRE, T1, T2, REGIM, SUT1, SUT2, L1, L2, L3
      integer SL1, SL2, D1, D2, D3, NRD1, NRD2, INF1, INF2, INF3
      integer A1, A2, A3, A4, S1, S2, S3, S4, S5, S6
      integer P1, P2, P3, P4, E1, E2, E3, E4, B1, B2
      common /SEK/ SEK(4)
      common /LRE/ LRE(20)
      common /TAB/ T1, T2(4)
      common /REGIM/ REGIM(16)
      common /SUT/ SUT1, SUT2
      common /LYG/ L1, L2, L3(4)
      common /SLY/ SL1, SL2
      common /DYD/ D1, D2, D3
      common /NRD/ NRD1(24), NRD2
      common /INF/ INF1, INF2, INF3
      common /ADR/ A1, A2, A3, A4
      common /SEP/ S1, S2, S3, S4, S5, S6
      common /PAGE/ P1(3), P2, P3, P4
      common /EGO/ E1(2400), E2(2400), E3(2400), E4(6201)
      data B1, B2 /6H      , 6H------/
      M1 = L3(1)
      M2 = L3(3)
      M3 = 0
      INF3 = 0
      M4 = T1
      M5 = 0
      M6 = 0
      if (SL1 .eq. 10) T1 = 1
      M7 = (P2 + P3) * 22 - 21
      go to 10
    5 T1 = T1 + 1
   10 call KOKSEK
      call ADRSEK
      if (SL1 .eq. 10) A2 = 22 * L2 - 21
      S1 = 0
   15 if (INF3 .ne. 1 .or. S1 .ne. 4) go to 20
      if (M6 .ne. 10) go to 20
      M8 = L3(1)
      M9 = L3(3)
      M5 = 10
      L3(1) = L3(2)
      L3(3) = L3(4)
      go to 70
   20 S1 = S1 + 1
      if (S1 .gt. 4) go to 90
      K = S1 + 2
      if (SEK(1) .ne. 1 .and. S1 .eq. 1) go to 15
      if (SEK(2) .ne. 1 .and. S1 .eq. 3) go to 15
      if (SL1 .eq. 10) go to 40
      if (LRE(K) .eq. 0) go to 15
      go to 40
   30 if (SL1 .eq. 10 .and. INF3 .eq. 1) go to 15
      call KOKSON
      if (S1 .ne. 2) go to 35
      if (M6 .eq. 10) go to 90
      if (L3(1) .ne. SEK(4)) go to 90
      if (REGIM(1) .eq. 1 .and. L3(3) .ne. SEK(3)) go to 90
   35 call WRREM
      if (SL1 .eq. 10 .and. S1 .gt. 2) go to 55
      go to 90
      if (M3 .eq. 10) go to 55
   40 INF2 = T1
      if (S1 .eq. 2) INF2 = T1 + 24
      if (S1 .gt. 2) go to 45
      N1 = SUT1
      INF1 = SUT1
      call RWINF
      SUT1 = INF1
      if (SL1 .ne. 10) go to 90
      go to 30
      go to 90
   45 if (S1 .eq. 4) INF2 = T1 + 24
      INF1 = SUT2
      call RWINF
      SUT2 = INF1
      if (SL1 .eq. 10) go to 30
      if (LRE(K) .ne. 0) go to 90
   55 if (M3 .eq. 10) go to 60
      M3 = 10
      call SEKDYD
      if (D1 .gt. 1) M6 = 10
   60 D1 = D1 - 1
      if (D1 .eq. 0) go to 70
      S5 = P2 * 22 + 1
      if (REGIM(1) .eq. 1) go to 62
      L3(1) = L3(1) + 1
      go to 66
   62 L3(3) = L3(3) + 1
      N2 = 64
      if (L3(3) .ne. 2) go to 64
      L3(3) = 0
      L3(1) = L3(1) + 1
      N2 = -64
   64 S2 = S2 + N2
      S3 = (M7 - S5) * 6 + S2
   66 if (D1 .eq. 1) S3 = (A2 - S5) * 6 + S2
      go to 35
   70 if (S1 .eq. 3) go to 90
      if (M6 .ne. 10) go to 90
      S1 = 2
      call ADRSEK
      if (SL1 .eq. 10) A2 = 22 * L2 - 21
      call KOKSON
      INF2 = T1 + 24
      INF1 = N1
      call RWINF
      SUT1 = INF1
      if (INF3 .eq. 1) go to 75
      call WRREM
   75 if (M5 .ne. 10) go to 80
      L3(1) = M8
      L3(3) = M9
      M5 = 0
   80 S1 = 4
   90 L3(1) = M1
      L3(3) = M2
      M3 = 0
      if (S1 .lt. 4) go to 15
      if (SL1 .ne. 10) go to 95
      if (T1 - NRD2 .lt. -1) go to 5
      SUT2 = 0B
      SUT1 = 0B
   95 T1 = M4
      L3(1) = M1
      L3(3) = M2
      return
      end
