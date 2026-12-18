C     Stub for the missing ENDPUS external referenced by library WRITUR.
C     Empty return: WRITUR calls ENDPUS on every in-page line (F2.le.F5),
C     so aliasing it to BEGPUS would advance the TOC sheet every entry.
      subroutine ENDPUS
      return
      end
