
******   FOR DELTA INITIAL ONLY **************************

      SUBROUTINE COR(POPCE)

cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Here calculated are the level populations in
****    Coronal Equilibrium for Tev and Eden given
**** output: POPCE
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)

      INCLUDE 'param.inc'

      REAL*4 DEGN,CIBM,DEGN0

c      REAL*4 PROBRR,PROBEX,PRAD,PROBDR,PICOR

      DIMENSION PROBEX(NIMIN:NIMAX,NTRMS,NTRMS),
     * PRAD(NIMIN:NIMAX,NTRMS*(NTRMS-1)/2)
     *  ,PICOR(NIMIN:NIMAX),PROBRR(NIMIN:NIMAX,NTRMS,NTRMS),
     * PROBDR(NIMIN:NIMAX,1)
     *  ,NI(NIMIN:NIMAX,NTRMS),
     * NATRM(NIMIN:NIMAX)
      DIMENSION POPCE(NIMIN:NIMAX,NTRMS),RRI(NIMIN:NIMAX,NIMIN:NIMAX),
     * NTOTRM(NIMIN:NIMAX)
      DIMENSION NTRM(NIMIN:NIMAX),CIBM(NIMIN:NIMAX,NTRMS),
     * R(NIMIN:NIMAX,NTRMS)
      DIMENSION ENRG(NIMIN:NIMAX,NTRMS),DEGN(NIMIN:NIMAX,NTRMS),
     * ENRG1(NIMIN:NIMAX,NTRMS)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS),
     * NTRM0(NIMIN:NIMAX)
      COMMON /DMTRM/NM1,NM2,NMT
      COMMON /NZ/NUCCH,NZ(NIMIN:NIMAX),NMIN(NIMIN:NIMAX)
      COMMON /NREAD/NI,NSPMIN,NELMAX,NSPMAX,NTRM,NTRM0,NATRM,NTOTRM
      COMMON/R/ ENRG1,ENRG,DEGN,CIBM
      COMMON/PARAM/TEV,TEV32,EDEN,ADEN,CHDEN,SMX,DENI,EDCN,TEV2,PT2
     * ,TEV232,RADIUS
      COMMON /CE/PRAD,PICOR,PROBEX,PROBRR,PROBDR
      COMMON /DMNSN/NDIM1

      POPCE=0.D0
      PRA=0.D0

      DO K = NSPMIN,NSPMAX-1
        PRR=0.D0

        DO K1 = 2,NTOTRM(K)
          
          PTOT=0.D0

          DO K2 = 1,K1-1
            PTOT=PTOT + PRAD(K,NIDX(NTRMS,K1,K2)) + PROBEX(K,K2,K1) ! <-- not real CORONA
          ENDDO                                         ! because of DEEXC

          DO K11 = 1,NTOTRM(K+1)
            PRR=PRR+PROBRR(K,K11,K1)
          ENDDO

          IF (PTOT.EQ.0.D0) THEN
            PRINT *,'> > > CORONA Warning: PTOT = 0 for ZI=',
     *        K,', Level ',K1,' ==>> CORONA failed'
            RETURN
          ENDIF
          R(K,K1)=PROBEX(K,K1,1)/PTOT

        ENDDO

**** PICOR: prob of ion from ground to ground

        RRI(K+1,K)=PICOR(K)/(PRR+PROBRR(K,1,1)+PROBDR(K,1))
      ENDDO

      POPCE(NSPMIN,1)=1.D0

      DO K = NSPMIN,NSPMAX-1
        POPCE(K+1,1) = POPCE(K,1)*RRI(K+1,K)
        DO K1 = 2,NTOTRM(K)
          POPCE(K,K1) = POPCE(K,1)*R(K,K1)
        ENDDO
      ENDDO

      TOT=0.D0

      DO L = NSPMIN,NSPMAX
        DO L1 = 1,NTOTRM(L)
          TOT = TOT + POPCE(L,L1)
        ENDDO
      ENDDO

      IF(TOT.EQ.0.D0) PRINT '('' TOT in COR = 0!'')'

15    POPCE=POPCE/TOT

      RETURN
      END
