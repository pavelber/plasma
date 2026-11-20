

******************************************************************

       SUBROUTINE LTE(POPLTE,POP)

cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Here calculated are the level populations in
****    Local Thermodynamical Equilibrium for Tev and Eden given
**** output: POPLTE
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc


      IMPLICIT REAL*8 (A-H,O-Z)

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0

      DIMENSION POPLTE(NIMIN:NIMAX,NTRMS),STS(NIMIN:NIMAX),POP(NDIM)
     * ,NTRM(NIMIN:NIMAX),CIBM(NIMIN:NIMAX,NTRMS),COEF(NIMIN:NIMAX),
     * NTRM0(NIMIN:NIMAX)
     * , ENRG(NIMIN:NIMAX,NTRMS),DEGN(NIMIN:NIMAX,NTRMS),
     * ENRG1(NIMIN:NIMAX,NTRMS)
     * ,POPT(NIMIN:NIMAX),NI(NIMIN:NIMAX,NTRMS),NATRM(NIMIN:NIMAX),
     * NTOTRM(NIMIN:NIMAX)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS)
      COMMON /DMTRM/NM1,NM2,NMT
      COMMON /NZ/ NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NREAD/ NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON /R/ ENRG1,ENRG,DEGN,CIBM
      COMMON /PARAM/ TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS

      RW   = 6.043D21*TEV32/EDEN
      STS  = 0.D0
      COEF = 0.D0
      POPT = 0.D0

      DO K=NSPMIN,NSPMAX
        DO K1=1,NTOTRM(K)
          COEF(K) = COEF(K)+ENRG1(K,K1)*DEGN(K,K1)*DEXP(-ENRG(K,K1)/TEV)
          STS(K)  = STS(K)+DEGN(K,K1)*DEXP(-ENRG(K,K1)/TEV)
        ENDDO
      ENDDO

      POPT(NSPMIN)=1.D0

      DO K1=NSPMIN+1,NSPMAX
       POPT(K1)=POPT(K1-1)*STS(K1)/STS(K1-1)*RW*DEXP(-ENRG1(K1-1,1)/TEV)
      ENDDO

      IF (NSPMAX.EQ.NUCCH+1) POPLTE(NUCCH+1,1)=POPT(NUCCH+1)

      DO K = NSPMIN,NSPMAX
        IF(K.EQ.NUCCH+1) EXIT
        CF=0.D0
        POPLTE(K,1) = 1.D0

        DO K1 = 1,NTOTRM(K)
          POPLTE(K,K1) = POPLTE(K,1)*DEGN(K,K1)/DEGN(K,1)
          POPLTE(K,K1) = POPLTE(K,K1)*DEXP(-ENRG(K,K1)/TEV)
          CF = CF + POPLTE(K,K1)
        ENDDO

        DO K2 = 1,NTOTRM(K)
          POPLTE(K,K2) = POPLTE(K,K2)/CF*POPT(K)
        ENDDO
      ENDDO

      TOT=0.D0

      DO L=NSPMIN,NSPMAX
        DO L1=1,NTOTRM(L)
          TOT = TOT + POPLTE(L,L1)
        ENDDO
      ENDDO

      POPLTE = POPLTE/TOT

c --- b coefficient
      OPEN (27,FILE='bcoeff.dat')
      DO M = NSPMIN,NSPMAX-1
        DO M1 = 1,NTOTRM(M)
          WRITE (27,'(E12.5,2x,E12.5)') 
     *      1.D0-ENRG1(M,M1)/ENRG1(M,1),
     *         POP(NMT(M,M1))/DEGN(M,M1)
     *        *DEGN(M+1,1)/POP(NMT(M+1,1))
     *        *RW*DEXP(-ENRG1(M,M1)/TEV)
        ENDDO
        WRITE (27,*)
      ENDDO
      CLOSE (27)
      
      RETURN
      END
