C=======================================================================
C     TOPAGE - Copy the current formatted line /STR/ into sheet image.
C
C     Writes columns IS2..IS3 of STR into row ND1 (word offset
C     (ND1-1)*22+1) of E1 (normal/forced), E2 (table overflow sheet 1),
C     or E3 (table overflow sheet 2), then clears STR(IS2..IS3) to
C     blanks and advances ND1 by REGIM(2)-1 extra lines for *nRL
C     line spacing.
C
C     Parameters: none (reads /STR/, /REGIM/, /SEK/, /TXT/; updates
C                 /EGO/, /STR/, /NDAB/).
C=======================================================================
      subroutine TOPAGE
      integer REGIM, SEK, T1, T2, E1, E2, E3, E4, NUST
      integer STR, IS1, IS2, IS3, ND1, ND2, ND3, ND4, B
      common /REGIM/ REGIM(16)
      common /SEK/ SEK(4)
      common /TXT/ T1(3), T2
      common /EGO/ E1(2400), E2(2400), E3(2400), E4(6201)
      common /NUST/ NUST(10)
      common /STR/ STR(24), IS1, IS2, IS3
      common /NDAB/ ND1, ND2, ND3, ND4
      data B /6H      /
      N = (ND1 - 1) * 22 + 1
      M = IS3 - IS2 + 1
      if (T2 .eq. 10) go to 20
      if (SEK(4) .ne. 1 .and. SEK(4) .ne. 2) go to 20
      if (SEK(4) .ne. 1) go to 10
      call RNSYMB(STR, IS2, E2(N), IS2, M)
      go to 30
   10 call RNSYMB(STR, IS2, E3(N), IS2, M)
      go to 30
   20 call RNSYMB(STR, IS2, E1(N), IS2, M)
   30 do 40 I = IS2, IS3
      call RSYMB(B, 1, STR, I)
   40 continue
      if (REGIM(2) .gt. 1) ND1 = ND1 + REGIM(2) - 1
      return
      end
