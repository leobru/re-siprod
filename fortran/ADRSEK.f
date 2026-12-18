C=======================================================================
C     ADRSEK - Compute sheet-image coordinates for the active cell
C              (Lithuanian "adresas sekcijos" = cell address).
C
C     Unpacks left/right column bounds NRD(T1) and NRD(T1+1), adds
C     left page margin P1 (plus 64 on right 2-up half when L3(3).ne.0)
C     into A3..A4, and converts top line L1 and current line ND1 into
C     22-word-per-line offsets A1, A2 in /ADR/.
C
C     Parameters: none (reads /NRD/, /TAB/, /PAGE/, /REGIM/, /LYG/,
C                 /NDAB/; updates /ADR/).
C=======================================================================
      subroutine ADRSEK
      integer L1, L2, L3, A1, A2, A3, A4, T1, T2, T3, T4, T5
      integer NRD, INR, P1, P2, ND1, ND2, REGIM, NL1, NL2
      common /LYG/ L1, L2, L3(4)
      common /ADR/ A1, A2, A3, A4
      common /TAB/ T1, T2, T3, T4, T5
      common /NRD/ NRD(24), INR
      common /PAGE/ P1, P2(5)
      common /NDAB/ ND1, ND2(3)
      common /REGIM/ REGIM(16)
      common /NDABL/ NL1, NL2
      A3 = 0
      A4 = 0
      N = T1 + 1
      call RSYMB(NRD, T1, A3, 6)
      call RSYMB(NRD, N, A4, 6)
      A3 = A3 + P1
      A4 = A4 + P1
      if (REGIM(1) .ne. 1) go to 10
      if (L3(3) .eq. 0) go to 10
      A3 = A3 + 64
      A4 = A4 + 64
   10 M1 = L1
      M2 = ND1
      A1 = 22 * M1 - 21
      A2 = 22 * M2 - 21
      return
      end
