

*******************************************************************

      SUBROUTINE STEADY(NDIM1,POPST,NN)

cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
****    Here calculated are the level populations in          ****
****    Collisional-Radiative Equilibrium                     ****
****    for Tev and Eden given                                ****
**** output: POPST
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc

      IMPLICIT REAL*8 (A-H,O-Z)

c      EXTERNAL F04ATF

      INCLUDE 'param.inc'

      DIMENSION POPST(NDIM1)
      DIMENSION NM1(NDIM),NM2(NDIM),NMT(NIMIN:NIMAX,NTRMS)
      COMMON /DMTRM/NM1,NM2,NMT
      COMMON /INTEGR/ AMAT(NDIM,NDIM)
      COMMON /TOLER/ TOLII,TOLSI,TOLSM
      COMMON /PROUT/ ITPR(NIMIN:NIMAX,NTRMS),IPR,IKU,ICOMP,IREC,NDEBUG

      ALLOCATABLE ST(:,:),IPIV(:),POPST1(:)


      IF (IREC.EQ.15) THEN  ! just this for time-dependent with no excitation
        POPST = 1.D0/NDIM1  ! to avoid zero-matelem for steady
        RETURN
      END IF

      
      
      ALLOCATE (ST(NDIM1-1,NDIM1-1),STAT=IFLAG)
        CALL CHALL('ST',IFLAG)
      ALLOCATE (IPIV(NDIM1-1),STAT=IFLAG)
        CALL CHALL('IPIV',IFLAG)
      ALLOCATE (POPST1(NDIM1-1),STAT=IFLAG)
        CALL CHALL('POPST1',IFLAG)
      

c      PRINT '(/,A,I3,"/",I5.5,/)', ' --- --- Level for diagonalization: ',NM1(NN),NM2(NN)

      IKK=0
10    IKK=IKK+1

      ST     = 0.D0
      POPST  = 0.D0
      POPST1 = 0.D0
c      ST1    = 0.D0
      
      COEFF = 1.D00 ! the final result should NOT depend on COEFF
      COEFF = -1.D0/AMAT(NN,NN) ! the final result should NOT depend on COEFF

      DO K = 1,NN-1
        POPST1(K) = -AMAT(K,NN)*COEFF
        DO K1 = 1,NN-1
          ST(K,K1) = AMAT(K,K1)
        ENDDO
        DO K1=NN+1,NDIM1
          ST(K,K1-1)= AMAT(K,K1)
        ENDDO
      ENDDO

      DO K=NN+1,NDIM1
        POPST1(K-1)= -AMAT(K,NN)*COEFF
        DO K1 = 1,NN-1
          ST(K-1,K1) = AMAT(K,K1)
        ENDDO
        DO K1=NN+1,NDIM1
          ST(K-1,K1-1)= AMAT(K,K1)
        ENDDO
      ENDDO

******************
      IFAIL=1

c----
       CALL DGESV(NDIM1-1,1,ST,NDIM1-1,IPIV,POPST1,NDIM1-1,IFAIL)
c       CALL DGEFS(ST,NDIM1-1,NDIM1-1,POPST1,1,IND,WORK,IWORK)   ! consistently give seg fault

       DO KS = 1,NDIM1-1
         POPST(KS) = POPST1(KS)
       ENDDO
c----

      DEALLOCATE (ST,STAT=IFLAG)
        CALL CHDALL('ST',IFLAG)
      DEALLOCATE (IPIV,STAT=IFLAG)
        CALL CHDALL('IPIV',IFLAG)

      IF (IFAIL.NE.0) THEN
        PRINT '(A,I5)',' DGESV: IFAIL =',IFAIL
        IF (IFAIL.EQ.1) THEN
          IF (IKK.NE.1) THEN
            NN = NN - 1
          ELSE
            NN = NDIM1/2 + 1
          ENDIF
          IF (NN.EQ.2) GOTO 20
          WRITE (6,'(A,i2,A)') 'Attempt No. ',IKK,' for STEADY failed...redoing.'
          WRITE (12,'(A,i2,A)') 'Attempt No. ',IKK,' for STEADY failed...redoing.'
          GOTO 10  
        ENDIF 
20      PRINT'(''STEADY: On exit from DGESV IFAIL ='',i8,4h !!!)',IFAIL
      ELSE
c        PRINT '(''  Successful  STEADY index: '',i5)',NN
      ENDIF

      TOT = COEFF

      DO L = 1,NDIM1-1
        TOT = TOT + POPST1(L)
      ENDDO

      IF(TOT.LE.0.D0) PRINT '('' ****** TOT(STEADY)='',1pd9.2)',TOT

      DO L = 1,NN-1
        POPST(L) = POPST1(L)/TOT
      ENDDO
      DO L = NDIM1,NN+1,-1
        POPST(L) = POPST1(L-1)/TOT
      ENDDO

      POPST(NN) = COEFF/TOT

      DEALLOCATE (POPST1,STAT=IFLAG)
        CALL CHDALL('POPST1',IFLAG)

c      do k1=1,ndim1
c        print*,popst(k1)
c      enddo

      RETURN
      END
