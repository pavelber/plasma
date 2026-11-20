
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

*** calculate ion populations

      SUBROUTINE POPION(NSPMIN,NSPMAX,NTOTRM,POPT,POP)
      IMPLICIT REAL*8 (A-H,O-Z)
      
      INCLUDE 'param.inc'
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS),
     *  POPT(NIMIN:NIMAX),POP(NDIM),NTOTRM(NIMIN:NIMAX)
      COMMON /DMTRM/NM1,NM2,NMT
      
      DO L1 = NSPMIN,NSPMAX
        POPT(L1) = 0.D0
        DO L2 = 1,NTOTRM(L1)
          POPT(L1) = POPT(L1) + POP(NMT(L1,L2))
        ENDDO
      ENDDO
      
      RETURN
      END SUBROUTINE POPION

ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

***   final output of ionization distribution

      SUBROUTINE FCSD(NSPMIN,NSPMAX,POPT,TEV,EDEN)
      INCLUDE 'param.inc'
      INTEGER JY
      REAL*8 POPT(NIMIN:NIMAX),TEV,EDEN
      
      OPEN (23,FILE='finalcsd.dat')
      WRITE (23,'(2(A,1PE11.5))') '# Zsp      Pop         Te = ',
     *   TEV,'  Ne = ',EDEN
      DO JY = NSPMIN,NSPMAX
        WRITE (23,'(I5,1PE18.8)') JY,POPT(JY)
      ENDDO
      CLOSE (23,STATUS='KEEP')
      
      RETURN
      END
