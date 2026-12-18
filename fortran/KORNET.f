C=======================================================================
C     KORNET - Skip blanks from column N in /INS/, reading next card
C              if the rest of the card is blank.
C
C     Scans INS starting at column N for the first non-blank character
C     (SC2.ne.8). If found, returns its column in M. Otherwise reads
C     the next card via GETSTR and returns M = I2.
C
C     Parameters:
C       N (in)  - 1-based start column in INS.
C       M (out) - 1-based column of first non-blank character.
C     Side effects: updates /SCANER/, and /INS/ if a new card is read.
C=======================================================================
      subroutine KORNET(N, M)
      integer INS, I1, I2, I3, SC1, SC2, SC3, N, M, I, K
      common /INS/ INS(24), I1, I2, I3
      common /SCANER/ SC1, SC2, SC3
      SC1 = N
      do 10 I = N, I3
      call SCAN
      if (SC2 .ne. 8) go to 20
   10 continue
      call GETSTR(K)
      M = I2
      return
   20 M = SC1 - 1
      return
      end
