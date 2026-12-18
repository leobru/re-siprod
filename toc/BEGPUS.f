C=======================================================================
C     BEGPUS - Advance to the next page in the TOC sheet buffer E4
C              (Lithuanian "beg puslapis" = begin page).
C
C     Clears the 4800-word TOC buffer E2 (/EGO/ tail) on first call
C     (J1.ne.10), increments TOC page count F1 (max 4 in 2-up mode,
C     2 in wide mode), selects sheet 1 or 2, updates line cursor F2,
C     and alternates left/right column offset F3 by +-64 in 2-up mode.
C
C     TOC variant: sheet 2 starts 109 lines (2398 words) into E2; the
C     library version adds 2400, a word count, to the line number F2.
C     Also sets the dot-fill end column F7 for the current column
C     (BEGTUR sets it once, wrong for the right column).
C
C     Parameters: none (reads /JAU/; updates /EGO/, /FOR/).
C     Errors: KLAIDA(101) if TOC exceeds sheet capacity.
C=======================================================================
      subroutine BEGPUS
      integer J1, J2, E1, E2, F1, F2, F3, F4, F5, F6, F7, F8, B
      common /JAU/ J1, J2
      common /EGO/ E1(8601), E2(4800)
      common /FOR/ F1, F2, F3, F4, F5, F6, F7, F8
      data B /6H      /
      if (J1 .eq. 10) go to 20
      do 10 I = 1, 4800
      E2(I) = B
   10 continue
   20 F1 = F1 + 1
      N1 = 1
      if (J2 .ne. 1) N1 = 2
      N2 = 4 / N1
      N3 = 0
      if (F1 .gt. N2) call KLAIDA(101)
      if (F1 .ge. 4 - N1) N3 = 109
      F2 = F4 + N3 + 1
      if (J2 .ne. 1) go to 99
      N4 = (F1 / 2) * 2
      F3 = F3 - 64
      if (N4 .eq. F1) F3 = F3 + 128
   99 F7 = F3 + F6 - 5
      return
      end
